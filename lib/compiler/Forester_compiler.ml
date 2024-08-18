type code = Code.t

type raw_tree = Code.tree = {
  source_path : string option;
  addr : string option;
  code : code
}

type syn_tree = Syn.tree

module Code = Code

let pp_code = Code.pp
let show_code = Code.show

let pp_raw_tree = Code.pp_tree
let show_raw_tree = Code.show_tree

let topo_fold_raw_trees f trees emp =
  Import_graph.topo_fold f (Import_graph.build_import_graph trees) emp


type unit_env = Expand.env
let empty_unit_env = Expand.init_env
let expand_tree = Expand.expand_tree

include Eval
include Parse

module Import_graph = Import_graph
