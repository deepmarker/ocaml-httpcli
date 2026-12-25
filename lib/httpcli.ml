open Core
open Async
open Httpun
module Content_encoding = Content_encoding

let src = Logs.Src.create "httpcli"

module Log = (val Logs.src_log src : Logs.LOG)

module Log_async = (val Logs_async.src_log src : Logs_async.LOG)

(* [`Closed] when [w] takes no more: it was closed, or a write has failed. *)
let write_iovec stop w (iov : Bigstring.t Faraday.iovec) =
  let write len =
    let src_pos = iov.off + (iov.len - len) in
    if Writer.is_closed w then None
    else
      Writer.write_direct w ~f:(fun buf ~pos ~len:room ->
          let willWrite = Int.min room len in
          Bigstring.blit ~src:iov.buffer ~src_pos ~dst:buf ~dst_pos:pos
            ~len:willWrite ;
          (willWrite, willWrite) )
  in
  let rec loop len =
    match write len with
    | None ->
        return `Closed
    | Some nbWritten when nbWritten = len ->
        return (`Ok iov.len)
    | Some nbWritten ->
        Writer.flushed_or_failed_unit w
        >>= fun () ->
        if Deferred.is_determined stop then return (`Ok iov.len)
        else loop (len - nbWritten)
  in
  loop iov.len

let write_iovecs stop w iovecs =
  Deferred.List.fold iovecs ~init:(`Ok 0) ~f:(fun result iovec ->
      match result with
      | `Closed ->
          return `Closed
      | `Ok _ when Deferred.is_determined stop ->
          Log.info (fun m -> m "flush_req: stop requested, stopping") ;
          return result
      | `Ok written -> (
          write_iovec stop w iovec
          >>| function `Closed -> `Closed | `Ok n -> `Ok (written + n) ) )

let flush_req stop conn w =
  let rec loop () =
    if Deferred.is_determined stop then Deferred.unit
    else
      match Client_connection.next_write_operation conn with
      | exception Failure _ ->
          (* Happens when Writer.close has been called, ignoring. *)
          Deferred.unit
      | `Write iovecs -> (
          try_with (fun () -> write_iovecs stop w iovecs)
          >>= function
          | Error exn ->
              Client_connection.report_exn conn exn ;
              Deferred.unit
          | Ok result ->
              Client_connection.report_write_result conn result ;
              loop () )
      | `Yield ->
          let iv = Ivar.create () in
          Client_connection.yield_writer conn (Ivar.fill_exn iv) ;
          Ivar.read iv >>= fun () -> loop ()
      | `Close _ ->
          Deferred.unit
  in
  loop ()

let read_response conn r =
  let handle_chunk buf ~pos ~len =
    let consumed = ref 0 in
    let rec loop pos len =
      match Client_connection.next_read_operation conn with
      | `Close ->
          return (`Stop ())
      | `Read -> (
          let nbRead = Client_connection.read conn buf ~off:pos ~len in
          consumed := !consumed + nbRead ;
          if 0 < nbRead && nbRead < len then loop (pos + nbRead) (len - nbRead)
          else
            (* Also when nothing was consumed: a parser that has failed consumes
               nothing more, and it is this call that reports the failure. *)
            match Client_connection.next_read_operation conn with
            | `Close ->
                return (`Stop ())
            | (`Read | `Yield) when nbRead = 0 ->
                return (`Consumed (!consumed, `Need_unknown))
            | `Read | `Yield ->
                return `Continue )
      | `Yield ->
          let iv = Ivar.create () in
          Client_connection.yield_reader conn (Ivar.fill_exn iv) ;
          Ivar.read iv >>= fun () -> loop pos len
    in
    loop pos len
  in
  Reader.read_one_chunk_at_a_time r ~handle_chunk
  >>= function
  | `Eof_with_unconsumed_data data ->
      (* The peer closed in the middle of the headers or of a chunk: [read_eof]
         reports it to the request's error handler. *)
      let (_ : int) =
        Client_connection.read_eof conn
          (Bigstring.of_string data)
          ~off:0 ~len:(String.length data)
      in
      Deferred.unit
  | `Stopped () ->
      Deferred.unit
  | `Eof ->
      let (_ : int) =
        Client_connection.read_eof conn (Bigstring.of_string "") ~off:0 ~len:0
      in
      Deferred.unit

(* httpun undoes "chunked" when it is alone. It gives any other body as it came,
   the chunks of "gzip, chunked" included. Some servers repeat the field for a
   body they have chunked once, the only number of times that RFC 9112 section
   6.1 allows. *)
let coding_of headers =
  let transfer = Headers.get_multi headers "transfer-encoding" in
  match
    List.map transfer ~f:String.lowercase
    |> List.dedup_and_sort ~compare:String.compare
  with
  | [] | [("" | "chunked" | "identity")] ->
      Headers.get_multi headers "content-encoding"
      |> Content_encoding.of_content_encoding
  | _ ->
      Content_encoding.fail_on_data
        (sprintf "Transfer-Encoding %s is not supported"
           (String.concat ~sep:", " transfer) )

let bbuf_of_body ?(outbuf = Bigstring.create 4096) ?(buf = Bigbuffer.create 512)
    headers body =
  let coding = coding_of headers in
  let module X = (val coding.m : Content_encoding.COMP) in
  let module X = X.Decompression in
  let ctx = X.create () in
  let iv = Ivar.create () in
  let outlen = Bigstring.length outbuf in
  Bigbuffer.clear buf ;
  let on_eof () =
    Ivar.fill_exn iv
      ( if X.finished ctx then Ok buf
        else Error (Failure "the compressed body ends early") )
  in
  let rec on_read inbuf ~off ~len =
    let rec loop inpos inlen =
      let nbR, nbW =
        X.decompress ctx ~inbuf ~inpos ~inlen ~outbuf ~outpos:0 ~outlen
      in
      Bigbuffer.add_bigstring buf (Bigstring.sub_shared outbuf ~pos:0 ~len:nbW) ;
      if nbR < inlen || nbW > 0 then loop (inpos + nbR) (inlen - nbR)
    in
    match loop off len with
    | () ->
        Body.Reader.schedule_read body ~on_eof ~on_read
    | exception exn ->
        Ivar.fill_exn iv (Error exn) ;
        Body.Reader.close body
  in
  Body.Reader.schedule_read body ~on_eof ~on_read ;
  Ivar.read iv >>| fun res -> X.free ctx ; Result.ok_exn res

let sexp_of_error : Client_connection.error -> Sexp.t = function
  | `Malformed_response msg ->
      [%sexp `Malformed_response (msg : string)]
  | `Invalid_response_body_length response ->
      [%sexp
        `Invalid_response_body_length
          (Format.asprintf "%a" Response.pp_hum response : string)]
  | `Exn exn ->
      [%sexp `Exn (exn : Exn.t)]

let send_on_socket ?config sock request ~error_handler ~response_handler =
  let fd = Socket.fd sock in
  let r = Reader.create fd and w = Writer.create fd in
  (* The caller closes [sock] only, and Async keeps a writer and its buffer
     until the writer itself is closed. *)
  upon (Fd.close_started fd) (fun () -> don't_wait_for (Writer.close w)) ;
  let conn = Client_connection.create ?config () in
  let body =
    Client_connection.request conn request ~error_handler ~response_handler
  in
  Monitor.detach_and_iter_errors (Writer.monitor w)
    ~f:(Client_connection.report_exn conn) ;
  don't_wait_for (flush_req (Deferred.never ()) conn w) ;
  don't_wait_for (read_response conn r) ;
  body

let error_handler iv err =
  Ivar.fill_if_empty iv (Or_error.error_s (sexp_of_error err))

let host_header url =
  let host = Uri.host_with_default ~default:"" url in
  let host = if String.mem host ':' then "[" ^ host ^ "]" else host in
  match (Uri.scheme url, Uri.port url) with
  | _, None | Some "http", Some 80 | Some "https", Some 443 ->
      host
  | _, Some port ->
      sprintf "%s:%d" host port

let default_headers url =
  [ ("Host", host_header url)
  ; ("User-Agent", "ocaml-httpcli")
  ; ("Accept", "*/*")
  ; ("Accept-Encoding", Content_encoding.(acceptable_content_encodings all)) ]

let update_headers (req : Request.t) hdrs =
  let headers =
    List.fold hdrs ~init:req.headers ~f:(fun headers (name, value) ->
        Headers.add_unless_exists headers name value )
  in
  {req with headers}

type body = Fixed of Bigstring.t

let fixed b = Fixed b

let body_headers = function
  | None ->
      []
  | Some (Fixed body) ->
      [("Content-Length", string_of_int (Bigstring.length body))]

let add_content_length (req : Request.t) body =
  match (body, req.meth) with
  | _ when Headers.mem req.headers "transfer-encoding" ->
      (* RFC 9112 section 6.2: never both. *)
      req
  | None, (`POST | `PUT | `Other "PATCH") ->
      (* RFC 9110 section 8.6 *)
      update_headers req [("Content-Length", "0")]
  | _ ->
      update_headers req (body_headers body)

(* What is left to send would hold up whoever closes [w], if the server has
   stopped reading. [flush_req] ends with [w]. *)
let drop_unsent w ~sent =
  if not (Deferred.is_determined sent && Writer.bytes_to_write w = 0) then
    don't_wait_for (Writer.close w ~force_close:Deferred.unit)

(* The answer can come before the end of the body. A server that took the
   request may still be reading the rest, and gets the 30 s that
   [Tcp.with_connection] gives a writer to finish. One that refused it has no use
   for the rest (RFC 9112 section 9.5). *)
let end_request w ~sent = function
  | Ok ((response : Response.t), _) when Status.is_successful response.status ->
      Clock_ns.with_timeout
        (Time_ns.Span.of_int_sec 30)
        (sent >>= fun () -> Writer.flushed_or_failed_unit w)
      >>| fun _ -> drop_unsent w ~sent
  | Ok _ | Error _ ->
      drop_unsent w ~sent ; Deferred.unit

let simple_call_string ?(stop = Deferred.never ()) ?config
    ?(headers = Headers.empty) ?body ~meth url ({r; w; _} : Async_uri.t) =
  let iv = Ivar.create () in
  let response_handler response body =
    Log.debug (fun m -> m "%a" Response.pp_hum response) ;
    Monitor.try_with_or_error (fun () ->
        bbuf_of_body response.headers body
        >>| fun bbuf ->
        Log.debug (fun m -> m ">>> %s" (Bigbuffer.contents bbuf)) ;
        (response, bbuf) )
    (* An error that ends the body has come first. *)
    >>> Ivar.fill_if_empty iv
  in
  let req = Request.create ~headers meth (Uri.path_and_query url) in
  let req = update_headers req (default_headers url) in
  let req = add_content_length req body in
  (* Nothing reuses the connection: RFC 9112 section 9.3. *)
  let req = update_headers req [("Connection", "close")] in
  Log.debug (fun m -> m "%a" Request.pp_hum req) ;
  let conn = Client_connection.create ?config () in
  let bodyW =
    Client_connection.request conn req ~error_handler:(error_handler iv)
      ~response_handler
  in
  Monitor.detach_and_iter_errors (Writer.monitor w)
    ~f:(Client_connection.report_exn conn) ;
  Option.iter body ~f:(fun (Fixed body) ->
      Body.Writer.schedule_bigstring bodyW body ) ;
  let given_to_w = Ivar.create () in
  Body.Writer.flush bodyW (fun _ -> Ivar.fill_if_empty given_to_w ()) ;
  Body.Writer.close bodyW ;
  (* Also when the connection fails, which [Body.Writer.flush] does not tell. *)
  upon (flush_req stop conn w) (Ivar.fill_if_empty given_to_w) ;
  don't_wait_for (read_response conn r) ;
  let sent = Ivar.read given_to_w in
  let ended =
    Ivar.read iv >>= fun res -> end_request w ~sent res >>| fun () -> res
  in
  choose
    [ choice ended Or_error.ok_exn
    ; choice stop (fun _ ->
          drop_unsent w ~sent ;
          Client_connection.shutdown conn ;
          failwith "Httpcli.simple_call_string: stopped" ) ]
