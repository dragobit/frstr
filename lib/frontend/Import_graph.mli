open Forester_core
open Forester_compiler

(*  module Gph : sig *)
(* -  type t *)
(*    val safe_succ : t -> addr -> addr list *)
(*    val safe_pred : t -> addr -> addr list *)
(*  end *)

include module type of Graph.Imperative.Digraph.Concrete (Addr)
(* type t *)

val build_import_graph : Code.tree list -> t
val topo_fold : (addr -> 'a -> 'a) -> t -> 'a -> 'a
