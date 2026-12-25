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
    (** Whether the input can end here: [false] in the middle of the data. *)

    val free : t -> unit
  end
end

module Encoding : sig
  type t = Compress | Identity | Gzip | Default | Other of string
  [@@deriving equal, compare]

  val of_string : string -> t

  val to_string : t -> string
end

type t = {encoding: Encoding.t; q: int; m: (module COMP); level: int}

val gzip : t

val identity : t

val all : t list

val of_string : string -> t option

val of_strings : string list -> t list

val of_content_encoding : string list -> t
(** The coding to undo for a message with these [Content-Encoding] header
    fields. Decompressing raises if it is not supported. *)

val fail_on_data : string -> t
(** No coding, but decompressing raises [Failure] with this message. *)

(* *)
val resolve_accept_encoding_header : t list -> string option -> t

val accept_encoding_header : t list -> string

val acceptable_content_encodings : t list -> string

val compress :
  t -> Bigbuffer.t -> inbuf:Bigstring.t -> outbuf:Bigstring.t -> string -> unit

module Accept : sig
  type t = {encoding: Encoding.t; q: int option}

  val create : ?q:int -> Encoding.t -> t

  val enc : t Angstrom.t

  val t : t list Angstrom.t

  val to_string : t list -> string

  val pp : Format.formatter -> t list -> unit

  val equal : t list -> t list -> bool
end
