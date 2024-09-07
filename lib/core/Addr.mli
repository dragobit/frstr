type t = Iri.t option
val t : t Repr.t

val pp : Format.formatter -> t -> unit

include Map.OrderedType with type t := t
include Graph.Sig.COMPARABLE with type t := t

val is_anon : t -> bool

val user_addr : host: string option -> string -> Iri.t
val hash_addr : host: string option -> string -> Iri.t
val fresh : host: string option -> Iri.t
val anon : t
