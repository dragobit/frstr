open Forester_compiler

(* type t *)

  type graphs = (module Forest_graphs.S)
val build : host: string -> graphs -> Router.t -> Forest_graph.t
(* val iter_edges : (string -> string -> unit) -> Forest_graph.t -> unit *)
(* val create : ?size: int -> unit -> t *)
(* val add_vertex : Forest_graph.t -> string -> unit *)
(* val remove_vertex : Forest_graph.t -> string -> unit *)
(* val add_edge : Forest_graph.t -> string -> string -> unit *)
(* val transitive_reduction : ?reflexive: bool -> t -> t *)
(* val of_list : host: string -> Code.tree list -> t *)
(* val dependents : t -> string -> string list *)
(* val dependencies : t -> string -> string list *)
(* val nb_vertex : t -> int *)
