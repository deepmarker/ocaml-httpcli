open Core
open Async
open Httpun

(** Content codings (gzip) the client negotiates and decodes. *)
module Content_encoding = Content_encoding

type body

val fixed : Bigstring.t -> body

val default_headers : Uri.t -> (string * string) list

val body_headers : body option -> (string * string) list

val flush_req :
  _ Deferred.t -> Client_connection.t -> Writer.t -> unit Deferred.t
(** Writes what the connection has to send, until it has sent all, the deferred
    is determined, or the writer is closed or has failed. The error of a failed
    write is in the monitor of the writer, and not given to the connection. *)

val read_response : Client_connection.t -> Reader.t -> unit Deferred.t

val send_on_socket :
     ?config:Config.t
  -> ([`Active], _) Socket.t
  -> Request.t
  -> error_handler:Client_connection.error_handler
  -> response_handler:Client_connection.response_handler
  -> Body.Writer.t
(** [send_on_socket sock request ~error_handler ~response_handler] sends
    [request] on [sock] and returns its body writer, which the caller writes
    and closes. The handlers are called as the response comes in. A connection
    that fails is an error for [error_handler], and nothing is raised. Closing
    [sock] ends the exchange. *)

val sexp_of_error : Client_connection.error -> Sexp.t
(** The error of a client connection, as a sexp. *)

val bbuf_of_body :
     ?outbuf:Bigstring.t
  -> ?buf:Bigbuffer.t
  -> Headers.t
  -> Body.Reader.t
  -> Bigbuffer.t Deferred.t
(** The whole body, decoded as its header fields say. Raises if it has a coding
    that is not supported, or if the coded data is wrong or ends early. *)

val simple_call_string :
     ?stop:_ Deferred.t
  -> ?config:Config.t
  -> ?headers:Headers.t
  -> ?body:body
  -> meth:Method.t
  -> Uri.t
  -> Async_uri.t
  -> (Response.t * Bigbuffer.t) Deferred.t
(** One request and its response, whole. [headers] come instead of the
    [default_headers] and [body_headers] of the same name. The connection cannot
    be used for another call, and the request says so to the server. [stop] ends
    the call with an error.

    When the server answers before it has the whole [body], the rest is still
    sent if the status is 2xx, for 30 s at most, and dropped otherwise. *)
