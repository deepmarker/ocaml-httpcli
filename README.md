# httpcli

A small HTTP/1.1 client layer over [httpun](https://github.com/anmonteiro/httpun)
and [Async](https://github.com/janestreet/async). httpun is a state machine with
no I/O; httpcli runs it on an Async `Reader` and `Writer`, and takes care of the
parts every client needs.

## What is in it

| | |
|---|---|
| `Httpcli.simple_call_string` | one request on an `Async_uri.t` connection, with an optional fixed body, answered with the response and its body in a `Bigbuffer.t` |
| `Httpcli.send_on_socket` | sends a request on a socket you own and gives back the body writer; the handlers run as the response comes in |
| `Httpcli.flush_req`, `read_response` | the write loop and the read loop of a `Client_connection.t` on a `Writer` and a `Reader`, for a client that builds its own requests |
| `Httpcli.bbuf_of_body` | collects a response (or request) body into a `Bigbuffer.t`, decoding its `Content-Encoding` on the way |
| `Httpcli.Content_encoding` | the codings negotiated in `Accept-Encoding` and decoded: gzip, through zlib in C on the caller's buffers (no copy per chunk) |
| `Httpcli.sexp_of_error` | a `Client_connection.error` as a sexp |

## Connection lifetime

httpun keeps a persistent connection readable for the next response, so the
loop started by `read_response` ends when the connection closes, not when a
response is complete. Own a connection for as long as you have a request on
it, and close it when you are done: `Async_uri.with_connection` does, and so
does `Fd.close` on a socket from `Tcp.connect_sock`. One reader per socket:
do not start a second `read_response` on a connection that has one.

`test/test_leak.ml` makes 3000 calls each through `simple_call_string` and
`send_on_socket` against a local keep-alive server and
requires the live heap and the number of open file descriptors not to grow.

## Build

```sh
opam install --deps-only --with-test .
dune build @install @runtest
```

`async-uri` and `httpun` are not yet in opam-repository at the versions
used here; build them from their repositories in the same dune workspace
([`vbmithr/async-uri`](https://github.com/vbmithr/async-uri),
[`anmonteiro/httpun`](https://github.com/anmonteiro/httpun)).

## License

ISC.
