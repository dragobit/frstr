open Forester_core

module T = Xml_tree

module type S = sig
  val parse : 'a Repr.ty -> string -> ('a, [`Msg of string]) result
  val print : 'a Repr.ty -> 'a -> string
end

module Make (_: Forest.S) : sig
  val render : ?minify: bool -> 'a Repr.ty -> 'a -> string
  val parse : 'a Repr.ty -> string -> ('a, [`Msg of string]) result
end
