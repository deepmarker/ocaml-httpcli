open Core
open Async

(* Calls to a server that plays a script: what its reply becomes for the
   caller, and what it received. *)

type step =
  | Read_body  (** as many bytes as [Content-Length] says *)
  | Send of string
  | Wait of Time_ns.Span.t
  | Reset
  | Close

type received =
  { mutable fields: (string * string) list  (** names in lower case *)
  ; mutable body: string }

let read_fields r =
  let rec loop fields =
    Reader.read_line r
    >>= function
    | `Eof | `Ok "" ->
        return (List.rev fields)
    | `Ok line ->
        let name, value = String.lsplit2_exn line ~on:':' in
        loop ((String.lowercase name, String.strip value) :: fields)
  in
  Reader.read_line r >>= fun _request_line -> loop []

let values received name =
  List.filter_map received.fields ~f:(fun (name', value) ->
      Option.some_if (String.equal name name') value )

let read_body r received =
  let len =
    match values received "content-length" with
    | [len] ->
        Int.of_string len
    | _ ->
        0
  in
  let buf = Bytes.create len in
  Reader.really_read r buf
  >>| function
  | `Ok ->
      Bytes.to_string buf
  | `Eof n ->
      Bytes.To_string.sub buf ~pos:0 ~len:n

(* Leaves the connection open after the script. *)
let serve script =
  let received = {fields= []; body= ""} in
  let played = Ivar.create () in
  let play r w = function
    | Read_body ->
        read_body r received >>| fun body -> received.body <- body
    | Send reply ->
        Writer.write w reply ;
        Writer.flushed_or_failed_unit w
    | Wait span ->
        Clock_ns.after span
    | Reset ->
        let fd = Writer.fd w in
        Socket.setopt
          (Socket.of_fd fd Socket.Type.tcp)
          Socket.Opt.linger (Some 0) ;
        Fd.close fd
    | Close ->
        Writer.close w
  in
  Tcp.Server.create ~on_handler_error:`Ignore
    Tcp.Where_to_listen.of_port_chosen_by_os (fun _ r w ->
      read_fields r
      >>= fun fields ->
      received.fields <- fields ;
      Deferred.List.iter script ~how:`Sequential ~f:(play r w)
      >>= fun () -> Ivar.fill_exn played () ; Deferred.never () )
  >>| fun server ->
  let port = Tcp.Server.listening_on server in
  let url = Uri.of_string (sprintf "http://127.0.0.1:%d/" port) in
  (server, url, received, Ivar.read played)

let seconds = Time_ns.Span.of_int_sec

(* The result of [f], once its connection is closed and it is certain that
   nothing is raised besides it. [Async_uri.with_connection] would log that
   instead of passing it on. *)
let call script f =
  serve script
  >>= fun (server, url, received, played) ->
  Async_uri.connect url
  >>= fun conn ->
  let raised = ref [] in
  let result =
    Monitor.try_with_or_error
      ~rest:(`Call (fun exn -> raised := exn :: !raised))
      (fun () -> f url conn)
    >>= fun result ->
    (* Gives what is left to send 5 s. *)
    Writer.close conn.w
    >>= fun () -> Reader.close conn.r >>= fun () -> played >>| fun () -> result
  in
  Clock_ns.with_timeout (seconds 2) result
  >>= fun result ->
  Scheduler.yield_until_no_jobs_remain ()
  >>= fun () ->
  Tcp.Server.close ~close_existing_connections:true server
  >>| fun () ->
  match (result, !raised) with
  | `Timeout, _ ->
      failwith "the call did not return"
  | _, exn :: _ ->
      failwithf "raised besides the result: %s" (Exn.to_string exn) ()
  | `Result result, [] ->
      ( Or_error.map result ~f:(fun (_, body) -> Bigbuffer.contents body)
      , received )

let expect_error result ~substring =
  match result with
  | Ok body ->
      failwithf "the call returned %S" body ()
  | Error error ->
      let error = Error.to_string_hum error in
      if not (String.is_substring error ~substring) then
        failwithf "the error is: %s" error ()

let ok = "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok"

let string_body s = Httpcli.fixed (Bigstring.of_string s)

let fixed_body () =
  let sent = String.init 300_000 ~f:(fun i -> Char.of_int_exn (i mod 251)) in
  call [Read_body; Send ok]
    (Httpcli.simple_call_string ~meth:`POST ~body:(string_body sent))
  >>| fun (result, received) ->
  [%test_result: string] (Or_error.ok_exn result) ~expect:"ok" ;
  [%test_result: string list]
    (values received "content-length")
    ~expect:["300000"] ;
  assert (String.equal received.body sent)

let empty_body () =
  call [Read_body; Send ok]
    (Httpcli.simple_call_string ~meth:`POST ~body:(string_body ""))
  >>| fun (result, received) ->
  [%test_result: string] (Or_error.ok_exn result) ~expect:"ok" ;
  [%test_result: string list] (values received "content-length") ~expect:["0"]

let large = Httpcli.fixed (Bigstring.create 16_000_000)

let refused_upload () =
  call
    [Send "HTTP/1.1 413 Content Too Large\r\nContent-Length: 7\r\n\r\ntoo big"]
    (Httpcli.simple_call_string ~meth:`POST ~body:large)
  >>| fun (result, _) ->
  [%test_result: string] (Or_error.ok_exn result) ~expect:"too big"

let upload_accepted_early () =
  call
    [Send ok; Wait (Time_ns.Span.of_int_ms 50); Read_body]
    (Httpcli.simple_call_string ~meth:`POST ~body:large)
  >>| fun (result, received) ->
  [%test_result: string] (Or_error.ok_exn result) ~expect:"ok" ;
  [%test_result: int] (String.length received.body) ~expect:16_000_000

let upload_reset_after_the_answer () =
  call
    [Send ok; Wait (Time_ns.Span.of_int_ms 50); Reset]
    (Httpcli.simple_call_string ~meth:`POST ~body:large)
  >>| fun (result, _) ->
  [%test_result: string] (Or_error.ok_exn result) ~expect:"ok"

(* The response is not read, so that only a write can fail. *)
let write_error_on_socket () =
  let headers = Httpun.Headers.of_list [("content-length", "16000000")] in
  let pause = Wait (Time_ns.Span.of_int_ms 50) in
  let send _url (conn : Async_uri.t) =
    let handled = Ivar.create () in
    let body =
      Httpcli.send_on_socket conn.s (Httpun.Request.create ~headers `POST "/")
        ~error_handler:(Ivar.fill_if_empty handled)
        ~response_handler:(fun _ _ -> () )
    in
    Httpun.Body.Writer.schedule_bigstring body (Bigstring.create 16_000_000) ;
    Httpun.Body.Writer.close body ;
    Ivar.read handled
    >>| fun error -> Error.raise_s (Httpcli.sexp_of_error error)
  in
  call
    [ Send "HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\nhal"
    ; pause
    ; Send "f"
    ; pause
    ; Reset ]
    send
  >>| fun (result, _) -> expect_error result ~substring:"Unix.Unix_error"

(* An upload that [flush_req] sends alone: without [simple_call_string], which
   watches the monitor of the writer, nor anyone to read the answer. *)
let flush_alone script ~meanwhile =
  let headers = Httpun.Headers.of_list [("content-length", "16000000")] in
  let send _url (conn : Async_uri.t) =
    Monitor.detach_and_iter_errors (Writer.monitor conn.w) ~f:ignore ;
    let errors = ref [] in
    let client = Httpun.Client_connection.create () in
    let body =
      Httpun.Client_connection.request client
        (Httpun.Request.create ~headers `POST "/")
        ~error_handler:(fun error ->
          errors := Httpcli.sexp_of_error error :: !errors )
        ~response_handler:(fun _ _ -> ())
    in
    Httpun.Body.Writer.schedule_bigstring body (Bigstring.create 16_000_000) ;
    Httpun.Body.Writer.close body ;
    don't_wait_for (meanwhile conn) ;
    Httpcli.flush_req (Deferred.never ()) client conn.w
    >>| fun () ->
    failwithf "flush_req ended, errors: %s"
      (Sexp.to_string [%sexp (!errors : Sexp.t list)])
      ()
  in
  call script send
  >>| fun (result, _) ->
  expect_error result ~substring:"flush_req ended, errors: ()"

let write_error () =
  flush_alone
    [Wait (Time_ns.Span.of_int_ms 50); Reset]
    ~meanwhile:(fun _ -> return ())

let writer_closed () =
  flush_alone [] ~meanwhile:(fun conn ->
      Clock_ns.after (Time_ns.Span.of_int_ms 50)
      >>= fun () -> Writer.close conn.w ~force_close:(return ()) )

let no_body () =
  Deferred.List.iter ~how:`Sequential
    [(`GET, []); (`POST, ["0"]); (`PUT, ["0"]); (`Other "PATCH", ["0"])]
    ~f:(fun (meth, expect) ->
      call [Send ok] (Httpcli.simple_call_string ~meth)
      >>| fun (_, received) ->
      [%test_result: string list]
        ~message:(Httpun.Method.to_string meth)
        (values received "content-length")
        ~expect )

let chunked_body () =
  let headers = Httpun.Headers.of_list [("transfer-encoding", "chunked")] in
  call [Send ok]
    (Httpcli.simple_call_string ~headers ~meth:`POST ~body:(string_body "hello"))
  >>| fun (_, received) ->
  [%test_result: string list] (values received "content-length") ~expect:[]

let host () =
  Deferred.List.iter ~how:`Sequential
    [ ("http://example.com/", "example.com")
    ; ("http://example.com:80/", "example.com")
    ; ("http://example.com:8080/", "example.com:8080")
    ; ("https://example.com:443/", "example.com")
    ; ("https://example.com:80/", "example.com:80")
    ; ("http://[::1]:8080/", "[::1]:8080") ]
    ~f:(fun (url, host) ->
      call [Send ok] (fun _ ->
          Httpcli.simple_call_string ~meth:`GET (Uri.of_string url) )
      >>| fun (_, received) ->
      [%test_result: string list] ~message:url (values received "host")
        ~expect:[host] )

let caller_headers () =
  let headers =
    Httpun.Headers.of_list [("host", "example.com"); ("user-agent", "test")]
  in
  call [Send ok] (Httpcli.simple_call_string ~headers ~meth:`GET)
  >>| fun (_, received) ->
  [%test_result: string list] (values received "host") ~expect:["example.com"] ;
  [%test_result: string list] (values received "user-agent") ~expect:["test"]

let connection () =
  call [Send ok] (Httpcli.simple_call_string ~meth:`GET)
  >>| fun (_, received) ->
  [%test_result: string list] (values received "connection") ~expect:["close"]

let not_http () =
  call [Send "<html>hello</html>"] (Httpcli.simple_call_string ~meth:`GET)
  >>| fun (result, _) -> assert (Result.is_error result)

let cut_short () =
  call
    [Send "HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\nhal"; Close]
    (Httpcli.simple_call_string ~meth:`GET)
  >>| fun (result, _) -> assert (Result.is_error result)

let stopped () =
  let stop = Clock_ns.after (Time_ns.Span.of_int_ms 50) in
  call [] (Httpcli.simple_call_string ~stop ~meth:`GET)
  >>| fun (result, _) -> expect_error result ~substring:"stopped"

let stopped_upload () =
  let stop = Clock_ns.after (Time_ns.Span.of_int_ms 50) in
  call [] (Httpcli.simple_call_string ~stop ~meth:`POST ~body:large)
  >>| fun (result, _) -> expect_error result ~substring:"stopped"

(* The read that was waiting when [stop] came is the last one. *)
let stopped_answer () =
  let ms = Time_ns.Span.of_int_ms in
  let piece = "5\r\nhello\r\n" in
  let start = "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n" ^ piece in
  let get url (conn : Async_uri.t) =
    let stop = Clock_ns.after (ms 50) in
    Monitor.try_with_or_error (fun () ->
        Httpcli.simple_call_string ~stop ~meth:`GET url conn )
    >>= fun result ->
    Clock_ns.after (ms 300)
    >>| fun () ->
    [%test_result: int]
      (Int63.to_int_exn (Reader.bytes_read conn.r))
      ~expect:(String.length (start ^ piece)) ;
    Or_error.ok_exn result
  in
  call [Send start; Wait (ms 100); Send piece; Wait (ms 100); Send piece] get
  >>| fun (result, _) ->
  expect_error result ~substring:"simple_call_string: stopped"

let gzip s =
  let buf = Bigbuffer.create 64 in
  Httpcli.Content_encoding.(compress gzip)
    buf ~inbuf:(Bigstring.create 4096) ~outbuf:(Bigstring.create 4096) s ;
  Bigbuffer.contents buf

let get_encoded coding body =
  call
    [ Send
        (sprintf
           "HTTP/1.1 200 OK\r\n\
            Content-Encoding: %s\r\n\
            Content-Length: %d\r\n\
            \r\n\
            %s"
           coding (String.length body) body ) ]
    (Httpcli.simple_call_string ~meth:`GET)
  >>| fst

let gzip_body () =
  get_encoded "gzip" (gzip "hello")
  >>| fun result ->
  [%test_result: string] (Or_error.ok_exn result) ~expect:"hello"

let not_gzip () =
  get_encoded "gzip" "plain text, whatever the header says"
  >>| expect_error ~substring:"incorrect header check"

let gzip_cut_short () =
  let whole = gzip "hello" in
  let cut = String.prefix whole in
  Deferred.List.iter ~how:`Sequential
    [cut 1; cut (String.length whole - 1); whole ^ cut 1]
    ~f:(fun body ->
      get_encoded "gzip" body >>| expect_error ~substring:"ends early" )

let empty_gzip_body () =
  get_encoded "gzip" ""
  >>| fun result -> [%test_result: string] (Or_error.ok_exn result) ~expect:""

let names_of_gzip () =
  Deferred.List.iter ["GZIP"; "x-gzip"; "identity, gzip"] ~how:`Sequential
    ~f:(fun coding ->
      get_encoded coding (gzip "hello")
      >>| fun result ->
      [%test_result: string] (Or_error.ok_exn result) ~expect:"hello" )

let no_coding () =
  Deferred.List.iter ["identity"; "none"] ~how:`Sequential ~f:(fun coding ->
      get_encoded coding "hello"
      >>| fun result ->
      [%test_result: string] (Or_error.ok_exn result) ~expect:"hello" )

let unsupported_codings () =
  Deferred.List.iter ["br"; "gzip, br"; "gzip, gzip"] ~how:`Sequential
    ~f:(fun coding ->
      get_encoded coding (gzip "hello") >>| expect_error ~substring:coding )

let unsupported_without_a_body () =
  get_encoded "br" ""
  >>| fun result -> [%test_result: string] (Or_error.ok_exn result) ~expect:""

let get_transferred codings body =
  let fields =
    String.concat (List.map codings ~f:(sprintf "Transfer-Encoding: %s\r\n"))
  in
  call
    [Send (sprintf "HTTP/1.1 200 OK\r\n%s\r\n%s" fields body); Close]
    (Httpcli.simple_call_string ~meth:`GET)
  >>| fst

let chunks = "5\r\nhello\r\n0\r\n\r\n"

let transfer_codings () =
  Deferred.List.iter ~how:`Sequential
    [ (["chunked"], chunks)
    ; (["Chunked"; "chunked"], chunks)
    ; (["identity"], "hello") ]
    ~f:(fun (codings, body) ->
      get_transferred codings body
      >>| fun result ->
      [%test_result: string] (Or_error.ok_exn result) ~expect:"hello" )

let unsupported_transfer_codings () =
  Deferred.List.iter ~how:`Sequential
    [ (["gzip"], gzip "hello")
    ; (["gzip, chunked"], chunks)
    ; (["gzip"; "chunked"], chunks)
    ; (["chunked, chunked"], chunks)
    ; (["chunked"; "identity"], chunks) ]
    ~f:(fun (codings, body) ->
      get_transferred codings body
      >>| expect_error ~substring:(String.concat ~sep:", " codings) )

let tests =
  [ ("a fixed body is sent whole", fixed_body)
  ; ("a fixed body can be empty", empty_body)
  ; ("the rest of a refused body is dropped", refused_upload)
  ; ("a body accepted before its end is sent whole", upload_accepted_early)
  ; ( "an answer stands if the body cannot be sent"
    , upload_reset_after_the_answer )
  ; ("send_on_socket: a write error goes to the handler", write_error_on_socket)
  ; ("flush_req ends when a write has failed", write_error)
  ; ("flush_req ends when the writer is closed", writer_closed)
  ; ("without a body, POST, PUT and PATCH say that its length is 0", no_body)
  ; ("a chunked body has no Content-Length", chunked_body)
  ; ("Host has the port, unless it is the default", host)
  ; ("the caller's headers replace the default ones", caller_headers)
  ; ("the server is told that the connection is not reused", connection)
  ; ("a reply that is not HTTP is an error", not_http)
  ; ("a body cut short is an error", cut_short)
  ; ("stop ends a call that has no answer", stopped)
  ; ("stop drops the rest of a body", stopped_upload)
  ; ("stop ends the reading of an answer", stopped_answer)
  ; ("a gzip body is decoded", gzip_body)
  ; ("a body that is not the gzip it says is an error", not_gzip)
  ; ("gzip data cut short is an error", gzip_cut_short)
  ; ("a gzip body can be empty", empty_gzip_body)
  ; ("gzip has several names", names_of_gzip)
  ; ("a body can say that it has no coding", no_coding)
  ; ("a coding that is not supported is an error", unsupported_codings)
  ; ( "a coding that is not supported can have an empty body"
    , unsupported_without_a_body )
  ; ("a chunked body is put together", transfer_codings)
  ; ( "a transfer coding that is not supported is an error"
    , unsupported_transfer_codings ) ]

let run (name, test) =
  Monitor.try_with ~extract_exn:true test
  >>| function
  | Ok () ->
      printf "ok   %s\n" name ; true
  | Error exn ->
      printf "FAIL %s: %s\n" name (Exn.to_string exn) ;
      false

let () =
  don't_wait_for
    ( Deferred.List.map tests ~how:`Sequential ~f:run
    >>= fun passed ->
    Shutdown.exit (if List.for_all passed ~f:Fn.id then 0 else 1) ) ;
  never_returns (Scheduler.go ())
