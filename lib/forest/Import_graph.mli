open Forester_compiler

type graphs = (module Forest_graphs.S)
val build : host: string -> graphs -> Router.t -> Forest_graph.t
val of_list : host: string -> graphs -> Code.tree list -> Forest_graph.t
