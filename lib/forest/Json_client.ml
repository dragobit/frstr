open Forester_prelude
open Forester_core

module T = Xml_tree

module type S = sig
  val parse : 'a Repr.ty -> string -> ('a, [`Msg of string]) result
  val print : 'a Repr.ty -> 'a -> string
end

module Make (F: Forest.S) : S = struct
  open Repr

  let parse = Repr.of_json_string 
  (* Compiler rejects eta-reduced form *)
  let print r a = Repr.to_json_string ~minify:true r a
end
