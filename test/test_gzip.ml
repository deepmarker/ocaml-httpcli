open Core

(* The gzip codec is the only one negotiated with venues and with Prometheus.
   Its C stub works in place on the caller's buffers, so what is worth pinning
   is the buffer arithmetic: tiny output buffers, input fed in pieces, and the
   end of the member. *)

let payload n =
  String.init n ~f:(fun i -> Char.of_int_exn (Char.to_int 'a' + (i * i mod 23)))

let compress ?(inbuf_len = 4096) ?(outbuf_len = 4096) msg =
  let buf = Bigbuffer.create 64 in
  Httpcli.Content_encoding.compress Httpcli.Content_encoding.gzip buf
    ~inbuf:(Bigstring.create inbuf_len)
    ~outbuf:(Bigstring.create outbuf_len)
    msg ;
  Bigbuffer.contents buf

(* the driver loop of [Httpcli.bbuf_of_body], with chunked input *)
let decompress ?(outbuf_len = 4096) ?(chunk = 1_000_000) data =
  let module X =
    (val Httpcli.Content_encoding.gzip.m : Httpcli.Content_encoding.COMP)
  in
  let ctx = X.Decompression.create () in
  let outbuf = Bigstring.create outbuf_len in
  let out = Buffer.create 64 in
  let len = String.length data in
  let rec feed pos =
    if pos < len then (
      let n = Int.min chunk (len - pos) in
      let inbuf = Bigstring.of_string (String.sub data ~pos ~len:n) in
      let rec loop inpos inlen =
        let nr, nw =
          X.Decompression.decompress ctx ~inbuf ~inpos ~inlen ~outbuf ~outpos:0
            ~outlen:outbuf_len
        in
        Buffer.add_string out (Bigstring.to_string outbuf ~len:nw) ;
        if nr < inlen || nw > 0 then loop (inpos + nr) (inlen - nr)
      in
      loop 0 n ;
      feed (pos + n) )
  in
  feed 0 ; X.Decompression.free ctx ; Buffer.contents out

let round_trips () =
  List.iter [0; 1; 100; 70_000; 1_500_000] ~f:(fun n ->
      let msg = payload n in
      assert (String.equal msg (decompress (compress msg))) )

let tiny_buffers () =
  let msg = payload 50_000 in
  assert (
    String.equal msg (decompress (compress ~inbuf_len:7 ~outbuf_len:5 msg)) ) ;
  assert (String.equal msg (decompress ~outbuf_len:3 (compress msg))) ;
  assert (String.equal msg (decompress ~chunk:11 (compress msg)))

let compresses () =
  let msg = payload 100_000 in
  assert (String.length (compress msg) < String.length msg / 5)

let reads_what_gzip_writes () =
  let dir = Filename_unix.temp_dir "test_gzip" "" in
  let src = Filename.concat dir "src" in
  let msg = payload 300_000 in
  Out_channel.write_all src ~data:msg ;
  let status =
    Stdlib.Sys.command (sprintf "gzip -n -6 %s" (Filename.quote src))
  in
  assert (status = 0) ;
  let gz = In_channel.read_all (src ^ ".gz") in
  assert (String.equal msg (decompress gz)) ;
  (* and gzip reads ours *)
  Out_channel.write_all (Filename.concat dir "ours.gz") ~data:(compress msg) ;
  let back =
    Core_unix.open_process_in
      (sprintf "gzip -dc %s" (Filename.quote (Filename.concat dir "ours.gz")))
    |> In_channel.input_all
  in
  assert (String.equal msg back) ;
  ignore (Stdlib.Sys.command (sprintf "rm -rf %s" (Filename.quote dir)) : int)

let every_member () =
  let first = payload 5_000 and second = payload 70_000 in
  let gz = compress first ^ compress "" ^ compress second in
  assert (String.equal (first ^ second) (decompress gz)) ;
  assert (String.equal (first ^ second) (decompress ~chunk:1 gz)) ;
  assert (String.equal (first ^ second) (decompress ~outbuf_len:3 gz)) ;
  assert (
    String.equal (first ^ second) (decompress (gz ^ String.make 50 '\000')) )

let trailing_bytes_ignored () =
  let msg = payload 1000 in
  assert (String.equal msg (decompress (compress msg ^ String.make 50 '\000')))

let corrupt_data_raises () =
  let gz = Bytes.of_string (compress (payload 1000)) in
  Bytes.set gz 30 (Char.of_int_exn (Char.to_int (Bytes.get gz 30) lxor 0xff)) ;
  match decompress (Bytes.to_string gz) with
  | _ ->
      failwith "corrupt gzip was accepted"
  | exception _ ->
      ()

(* A context that is dropped waits for the GC, which must know its size. *)
let dropped_contexts_are_freed () =
  let module X =
    (val Httpcli.Content_encoding.gzip.m : Httpcli.Content_encoding.COMP)
  in
  for _ = 1 to 5_000 do
    ignore (Sys.opaque_identity (X.Compression.create 6) : X.Compression.t)
  done ;
  let kilobytes = (Core_unix.Resource_usage.get `Self).maxrss in
  if Int64.(kilobytes > 200_000L) then
    failwithf "5000 unused contexts took %Ld kB" kilobytes ()

let negotiation () =
  let pick h =
    Httpcli.Content_encoding.Encoding.to_string
      (Httpcli.Content_encoding.resolve_accept_encoding_header
         Httpcli.Content_encoding.all h )
        .encoding
  in
  assert (String.equal (pick (Some "gzip")) "gzip") ;
  assert (String.equal (pick (Some "gzip, deflate, br, zstd")) "gzip") ;
  assert (String.equal (pick (Some "br, zstd")) "identity") ;
  assert (String.equal (pick (Some "identity")) "identity") ;
  assert (String.equal (pick None) "identity")

let () =
  round_trips () ;
  tiny_buffers () ;
  compresses () ;
  reads_what_gzip_writes () ;
  every_member () ;
  trailing_bytes_ignored () ;
  corrupt_data_raises () ;
  dropped_contexts_are_freed () ;
  negotiation () ;
  print_endline "gzip: ok"
