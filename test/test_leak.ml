open Core
open Async

(* Thousands of calls against a local keep-alive server: neither the live
   heap nor the number of open file descriptors may grow with the number of
   calls. A reader or writer left running per call (detached on a connection
   that is never closed) shows up in both. *)

let body = String.make 4096 'x'

let request_handler _addr ({Gluten.Reqd.reqd; _} : Httpun.Reqd.t Gluten.Reqd.t)
    =
  let open Httpun in
  let headers =
    Headers.of_list
      [ ("content-type", "text/plain")
      ; ("content-length", Int.to_string (String.length body)) ]
  in
  Reqd.respond_with_string reqd (Response.create ~headers `OK) body

let error_handler _addr ?request:_ _error start_response =
  Httpun.Body.Writer.close (start_response Httpun.Headers.empty)

let open_fds () = Sys_unix.ls_dir "/proc/self/fd" |> List.length

let live_words () = Gc.full_major () ; Gc.compact () ; (Gc.stat ()).live_words

let one url =
  Async_uri.with_connection url (fun conn ->
      Httpcli.simple_call_string ~meth:`GET url conn )
  >>| fun (resp, buf) ->
  assert (Httpun.Status.is_successful resp.status) ;
  assert (Bigbuffer.length buf = String.length body)

(* A client that owns its socket closes that socket, and nothing else. *)
let one_on_socket where =
  Tcp.connect_sock where
  >>= fun sock ->
  let iv = Ivar.create () in
  let body_writer =
    Httpcli.send_on_socket sock
      (Httpun.Request.create
         ~headers:(Httpun.Headers.of_list [("host", "localhost")])
         `GET "/" )
      ~error_handler:(fun err -> raise_s (Httpcli.sexp_of_error err))
      ~response_handler:(fun resp body ->
        Httpcli.bbuf_of_body resp.headers body >>> Ivar.fill_exn iv )
  in
  Httpun.Body.Writer.close body_writer ;
  Ivar.read iv
  >>= fun buf ->
  assert (Bigbuffer.length buf = String.length body) ;
  Fd.close (Socket.fd sock)

let rec repeat n f =
  if n = 0 then Deferred.unit else f () >>= fun () -> repeat (n - 1) f

let main () =
  Tcp.Server.create_sock ~on_handler_error:`Raise
    (Tcp.Where_to_listen.of_port 0)
    (Httpun_async.Server.create_connection_handler ~request_handler
       ~error_handler )
  >>= fun server ->
  let port = Tcp.Server.listening_on server in
  let url = Uri.of_string (sprintf "http://127.0.0.1:%d/" port) in
  let where =
    Tcp.Where_to_connect.of_host_and_port
      (Host_and_port.create ~host:"127.0.0.1" ~port)
  in
  let calls () = one url >>= fun () -> one_on_socket where in
  repeat 500 calls
  >>= fun () ->
  (* let closes finish *)
  after (Time_float.Span.of_ms 200.)
  >>= fun () ->
  let w0 = live_words () and f0 = open_fds () in
  let n = 3000 in
  repeat n calls
  >>= fun () ->
  after (Time_float.Span.of_ms 200.)
  >>= fun () ->
  let w1 = live_words () and f1 = open_fds () in
  printf "live words %d -> %d, fds %d -> %d over %d calls\n" w0 w1 f0 f1 (2 * n) ;
  (* a leak of even 100 words a call is 300k words *)
  if w1 - w0 > 100_000 then failwith "live heap grows with the number of calls" ;
  if f1 - f0 > 2 then failwith "file descriptors grow with the number of calls" ;
  Deferred.unit

let () =
  don't_wait_for
    ( Monitor.try_with main
    >>= function
    | Ok () ->
        Shutdown.exit 0
    | Error exn ->
        eprintf "%s\n%!" (Exn.to_string exn) ;
        Shutdown.exit 1 ) ;
  never_returns (Scheduler.go ())
