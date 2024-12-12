(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Forester_compiler

(* type t *)

type analysis_env = {
  graph: Forest_graph.t;
  follow: bool;
  forest: State.t
}

(* module V: *)
(* sig *)
(*   type t = Vertex.t *)
(*   val compare : t -> t -> int *)
(*   val hash : t -> int *)
(*   val equal : t -> t -> bool *)
(*   type label = t *)
(*   val create : label -> t *)
(*   val label : t -> label *)
(*   (* val fold_vertex : (t -> 'a -> 'a) -> t -> 'a -> 'a *) *)
(* end *)
(**)
(* val fold_vertex : (V.t -> 'a -> 'a) -> t -> 'a -> 'a *)
(**)
(* val create : ?size: int -> unit -> t *)
(* val add_vertex : t -> Vertex.t -> unit *)
(* val add_edge : t -> Vertex.t -> Vertex.t -> unit *)
(* val transitive_reduction : ?reflexive: bool -> t -> t *)
(* val build : Code.tree list -> t *)

val build : State.t -> Forest_graph.t
val run_builder : ?root: iri -> analysis_env -> Forest_graph.t
val dependencies : host: string -> Code.tree -> State.t -> Forest_graph.t
(* val topo_fold : (Vertex.t -> 'a -> 'a) -> Forest_graph.t -> 'a -> 'a *)

(* val nb_vertex : t -> int *)
(* val nb_edges : t -> int *)

(* val iter_edges : (V.t -> V.t -> unit) -> t -> unit *)
