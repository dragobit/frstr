open Forester_core
module T = Xml_tree

module type S =
  sig
    val parse : 'a Repr.ty -> string -> ('a, [ `Msg of string ]) result
    val print : 'a Repr.ty -> 'a -> string
  end

module Make :
  functor (_ : Forest.S) -> S

