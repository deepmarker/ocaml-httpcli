open Core

module type COMP = sig
  module Compression : sig
    type t

    val create : int -> t

    val compress :
         t
      -> inbuf:Bigstring.t
      -> inpos:int
      -> inlen:int
      -> outbuf:Bigstring.t
      -> outpos:int
      -> outlen:int
      -> int * int

    val flush : t -> outbuf:Bigstring.t -> outpos:int -> outlen:int -> int * int

    val endstream :
      t -> outbuf:Bigstring.t -> outpos:int -> outlen:int -> int * int

    val free : t -> unit
  end

  module Decompression : sig
    type t

    val create : unit -> t

    val decompress :
         t
      -> inbuf:Bigstring.t
      -> inpos:int
      -> inlen:int
      -> outbuf:Bigstring.t
      -> outpos:int
      -> outlen:int
      -> int * int

    val finished : t -> bool

    val free : t -> unit
  end
end

module Encoding = struct
  type t = Compress | Identity | Gzip | Default | Other of string
  [@@deriving equal, compare]

  let of_string = function
    | "compress" ->
        Compress
    | "identity" ->
        Identity
    | "gzip" ->
        Gzip
    | "*" ->
        Default
    | s ->
        Other s

  let to_string = function
    | Compress ->
        "compress"
    | Identity ->
        "identity"
    | Gzip ->
        "gzip"
    | Default ->
        "*"
    | Other s ->
        s

  let quality = function Gzip -> 999 | Identity -> 100 | _ -> 0
end

module Accept = struct
  open Angstrom

  type t = {encoding: Encoding.t; q: int option} [@@deriving equal, compare]

  let create ?q encoding = {encoding; q}

  (* Order decreasing by quality *)
  let compare {q= x; _} {q= y; _} =
    Int.compare (Option.value ~default:1000 y) (Option.value ~default:1000 x)

  let ows = skip_while (function ' ' | '\t' -> true | _ -> false)

  let weight =
    take_while1 (function '0' .. '9' | '.' -> true | __ -> false)
    >>| fun x -> Int.of_float (1e3 *. float_of_string x)

  let q = ows *> char ';' *> ows *> string "q=" *> weight

  let sep = char ',' *> skip_while (function ' ' -> true | _ -> false)

  let enc =
    take_while (function ';' | ',' -> false | _ -> true)
    >>= fun x ->
    option None (q >>| Option.some)
    >>| fun q -> {encoding= Encoding.of_string x; q}

  let t = map end_of_input ~f:(fun () -> []) <|> sep_by sep enc

  let to_string vs =
    let to_string {encoding; q} =
      match q with
      | None ->
          Encoding.to_string encoding
      | Some q ->
          Printf.sprintf "%s;q=%.3f"
            (Encoding.to_string encoding)
            (float q *. 1e-3)
    in
    String.concat ~sep:"," (List.map ~f:to_string vs)

  let pp ppf t = Format.pp_print_string ppf (to_string t)

  let equal a b = try List.for_all2_exn ~f:equal a b with _ -> false
end

type t = {encoding: Encoding.t; q: int; m: (module COMP); level: int}
[@@deriving fields]

let accept_encoding_header es =
  let es = List.map ~f:(fun {encoding; q; _} -> Accept.create ~q encoding) es in
  Accept.to_string es

let acceptable_content_encodings es =
  Accept.to_string
    ( List.map ~f:(fun {encoding; q; _} -> Accept.create ~q encoding) es
    |> List.sort ~compare:Accept.compare )

module Identity = struct
  module Compression = struct
    type t = unit option

    let create _level = Some ()

    let compress _ ~inbuf ~inpos ~inlen ~outbuf ~outpos ~outlen =
      let willBlit = min inlen outlen in
      Bigstringaf.blit inbuf ~src_off:inpos outbuf ~dst_off:outpos ~len:willBlit ;
      (willBlit, willBlit)

    let flush _ ~outbuf:_ ~outpos:_ ~outlen:_ = (0, 0)

    let endstream _ ~outbuf:_ ~outpos:_ ~outlen:_ = (0, 0)

    let free _ = ()
  end

  module Decompression = struct
    type t = unit option

    let create () = Some ()

    let decompress _ ~inbuf ~inpos ~inlen ~outbuf ~outpos ~outlen =
      let willBlit = min inlen outlen in
      Bigstringaf.blit inbuf ~src_off:inpos outbuf ~dst_off:outpos ~len:willBlit ;
      (willBlit, willBlit)

    let finished _ = true

    let free _ = ()
  end
end

module Gzip = struct
  type t

  external deflate_create : int -> t = "httpcli_gzip_deflate_create"

  external inflate_create : unit -> t = "httpcli_gzip_inflate_create"

  external free : t -> unit = "httpcli_gzip_free"

  external deflate :
       t
    -> Bigstring.t
    -> int
    -> int
    -> Bigstring.t
    -> int
    -> int
    -> int
    -> int * int = "httpcli_gzip_deflate_bytecode" "httpcli_gzip_deflate"

  external inflate :
    t -> Bigstring.t -> int -> int -> Bigstring.t -> int -> int -> int * int
    = "httpcli_gzip_inflate_bytecode" "httpcli_gzip_inflate"

  external inflate_finished : t -> bool = "httpcli_gzip_inflate_finished"

  module Compression = struct
    type nonrec t = t

    let create = deflate_create

    let compress t ~inbuf ~inpos ~inlen ~outbuf ~outpos ~outlen =
      deflate t inbuf inpos inlen outbuf outpos outlen 0

    (* For flush and finish the first component is 1 while output is pending. *)
    let flush t ~outbuf ~outpos ~outlen =
      deflate t outbuf 0 0 outbuf outpos outlen 1

    let endstream t ~outbuf ~outpos ~outlen =
      deflate t outbuf 0 0 outbuf outpos outlen 2

    let free = free
  end

  module Decompression = struct
    type nonrec t = t

    let create = inflate_create

    let decompress t ~inbuf ~inpos ~inlen ~outbuf ~outpos ~outlen =
      inflate t inbuf inpos inlen outbuf outpos outlen

    let finished = inflate_finished

    let free = free
  end
end

let gzip =
  let encoding = Encoding.Gzip in
  Fields.create ~encoding
    ~q:(Encoding.quality encoding)
    ~m:(module Gzip)
    ~level:6

let identity =
  let encoding = Encoding.Identity in
  Fields.create ~encoding
    ~q:(Encoding.quality encoding)
    ~m:(module Identity)
    ~level:0

let all = [gzip; identity]

let all_by_name = [("gzip", gzip); ("identity", identity)]

let of_string s = List.Assoc.find ~equal:String.equal all_by_name s

let of_strings s = List.filter_map ~f:of_string s

(* Not before there is data: the reply to a HEAD has none, and others can be
   empty too. *)
let fail_on_data message =
  let module M = struct
    module Compression = Identity.Compression

    module Decompression = struct
      include Identity.Decompression

      let decompress _ ~inbuf:_ ~inpos:_ ~inlen:_ ~outbuf:_ ~outpos:_ ~outlen:_
          =
        failwith message
    end
  end in
  {identity with m= (module M)}

let of_content_encoding values =
  let codings =
    List.concat_map values ~f:(String.split ~on:',')
    |> List.map ~f:(fun coding -> String.lowercase (String.strip coding))
    (* "none" is no registered coding, but servers send it. *)
    |> List.filter ~f:(function "" | "identity" | "none" -> false | _ -> true)
  in
  match codings with
  | [] ->
      identity
  | [("gzip" | "x-gzip")] ->
      gzip
  | _ ->
      fail_on_data
        (sprintf "Content-Encoding %s is not supported"
           (String.concat ~sep:", " codings) )

let resolve_accept_encoding_header provided header =
  let requested =
    match header with
    | None ->
        []
    | Some accept_encoding ->
        let accepted_encodings =
          Result.ok_or_failwith
            (Angstrom.parse_string ~consume:All Accept.t accept_encoding)
        in
        (* Add our default quality metrics when client doesn't care. *)
        let accepted_encodings =
          List.map
            ~f:(fun (x : Accept.t) ->
              { x with
                q= Option.first_some x.q (Some (Encoding.quality x.encoding)) } )
            accepted_encodings
        in
        List.sort ~compare:Accept.compare accepted_encodings
  in
  let rec loop = function
    | [] ->
        identity
    | h :: t -> (
        List.find
          ~f:(fun {encoding; _} -> Encoding.equal h.Accept.encoding encoding)
          provided
        |> function Some x -> x | None -> loop t )
  in
  loop requested

let compress enc buf ~inbuf ~outbuf msg =
  let open Core in
  let module C = (val enc.m : COMP) in
  let ctx = C.Compression.create enc.level in
  Bigbuffer.clear buf ;
  let outpos = 0 in
  let inlen = Bigstring.length inbuf in
  let outlen = Bigstring.length outbuf in
  let rec compressBuf inpos inlen =
    let nbR, nbW =
      C.Compression.compress ctx ~inbuf ~outbuf ~outpos ~outlen ~inpos ~inlen
    in
    Bigbuffer.add_bigstring buf (Bigstring.sub_shared outbuf ~len:nbW) ;
    if inlen > nbR then compressBuf (inpos + nbR) (inlen - nbR)
  in
  let len = String.length msg in
  let rec readMsg pos =
    if pos < len then (
      let wantBlit = len - pos in
      let willBlit = min wantBlit inlen in
      Bigstring.From_string.blit ~src:msg ~src_pos:pos ~dst:inbuf ~dst_pos:0
        ~len:willBlit ;
      compressBuf 0 willBlit ;
      readMsg (pos + willBlit) )
    else
      let rec loop () =
        let rem, nbW = C.Compression.endstream ctx ~outbuf ~outpos ~outlen in
        Bigbuffer.add_bigstring buf (Bigstring.sub_shared outbuf ~len:nbW) ;
        if rem > 0 then loop ()
      in
      loop ()
  in
  readMsg 0 ; C.Compression.free ctx
