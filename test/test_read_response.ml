open Core
open Async
open Httpun

let test_read_response_ends_when_the_peer_closes () =
  let input, input_writer = Pipe.create () in
  Reader.of_pipe (Info.of_string "HTTP response") input
  >>= fun reader ->
  let response_body = Ivar.create () in
  let request = Request.create `GET "/" in
  let conn = Client_connection.create () in
  let request_body =
    Client_connection.request conn request
      ~error_handler:(fun error ->
        failwiths ~here:[%here] "unexpected HTTP error" error
          Httpcli.sexp_of_error )
      ~response_handler:(fun response body ->
        don't_wait_for
          ( Httpcli.bbuf_of_body response.headers body
          >>| fun body -> Ivar.fill_exn response_body (Bigbuffer.contents body)
          ) )
  in
  Body.Writer.close request_body ;
  let read_finished = Httpcli.read_response conn reader in
  Pipe.write input_writer
    "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: keep-alive\r\n\r\nok"
  >>= fun () ->
  Ivar.read response_body
  >>= fun body ->
  assert (String.equal body "ok") ;
  (* httpun keeps a persistent connection readable for the next response, so
     the loop ends when the peer closes, which is what [with_connection] does
     when it is done with the socket. *)
  Pipe.close input_writer ;
  Clock_ns.with_timeout (Time_ns.Span.of_int_sec 1) read_finished
  >>= function
  | `Result () ->
      Deferred.unit
  | `Timeout ->
      failwith "HTTP reader remained active after the peer closed"

let () =
  don't_wait_for
    ( Monitor.try_with test_read_response_ends_when_the_peer_closes
    >>= function
    | Ok () ->
        Shutdown.exit 0
    | Error exn ->
        eprintf "%s\n%!" (Exn.to_string exn) ;
        Shutdown.exit 1 ) ;
  never_returns (Scheduler.go ())
