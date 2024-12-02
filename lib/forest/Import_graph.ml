open Forester_prelude
open Forester_compiler
open Forest_graphs
open Forester_core

module T = Types

type graphs = (module Forest_graphs.S)

type analysis_env = {
  host: string;
  follow: bool;
  graphs: graphs;
  router: Router.t;
}

module Analysis_env = Algaeff.Reader.Make(struct type t = analysis_env end)

let rec analyse_tree roots (tree : Forester_compiler.Code.tree) =
  let env = Analysis_env.read () in
  let (module Graphs) = env.graphs in
  let host = env.host in
  let addr = tree.addr in
  let code = tree.code in
  let roots =
    Option.fold
      ~none: roots
      ~some: (
        fun x -> x :: roots
      )
      addr
  in
  analyse_code roots code;
  begin
    let@ addr = Option.iter @~ addr in
    let iri = Iri_scheme.user_iri ~host addr in
    Graphs.register_iri iri;
  end;

and analyse_code roots code =
  List.iter (analyse_node roots) code

and analyse_node roots (node : Forester_compiler.Code.node Asai.Range.located) =
  let env = Analysis_env.read () in
  let (module Graphs) = env.graphs in
  let follow = env.follow in
  let host = env.host in
  match node.value with
  | Import (_, dep) ->
    let imported_iri = Iri_scheme.user_iri ~host dep in
    let@ addr = List.iter @~ roots in
    let source = T.Iri_vertex (Iri_scheme.user_iri ~host addr) in
    let target = T.Iri_vertex imported_iri in
    Graphs.add_edge Builtin_relation.imports ~source ~target;
    begin
      if follow then
        let host = env.host in
        match Router.resolve_tree env.router imported_iri with
        | None -> ()
        | Some tree ->
          analyse_tree [] tree
      else ()
    end
  | Subtree (addr, code) -> analyse_tree roots { addr; code; source_path = None }
  | Scope code | Namespace (_, code) | Group (_, code) | Math (_, code) | Let (_, _, code) | Fun (_, code) | Def (_, _, code) ->
    analyse_code roots code
  | Object { methods; _ } | Patch { methods; _ } ->
    let@ _, code = List.iter @~ methods in
    analyse_code roots code
  | Dx_prop (rel, args) ->
    analyse_code roots rel;
    List.iter (analyse_code roots) args
  | Dx_sequent (concl, premises) ->
    analyse_code roots concl;
    List.iter (analyse_code roots) premises
  | Dx_query (_, positives, negatives) ->
    List.iter (analyse_code roots) positives;
    List.iter (analyse_code roots) negatives
  | Text _ | Hash_ident _ | Xml_ident (_, _) | Verbatim _ | Ident _ | Open _ | Put (_, _) | Default (_, _) | Get _ | Decl_xmlns (_, _) | Call (_, _) | Alloc _ | Dx_var _ | Dx_const_content _ | Dx_const_iri _ | Comment _ | Error _ -> ()

let of_list ~host graphs (trees : Code.tree list) =
  let module Graphs = (val graphs : Forest_graphs.S) in
  Logs.app (fun m -> m "building graph from %i trees" (List.length trees));
  let env =
    {
      host;
      graphs;
      follow = false;
      (* Don't need to read from fs...*)
      router = Fs (Hashtbl.create 0)
    }
  in
  let@ () = Analysis_env.run ~env in
  begin
    let@ tree = List.iter @~ trees in
    analyse_tree [] tree
  end;
  Graphs.get_rel Edges Builtin_relation.imports

let dependencies ~host graphs tree router =
  let module Graphs = (val graphs : Forest_graphs.S) in
  let env = { host; graphs; router; follow = true } in
  let@ () = Analysis_env.run ~env in
  analyse_tree [] tree;
  Graphs.get_rel Edges Builtin_relation.imports

let build ~host graphs router =
  let module Graphs = (val graphs : Forest_graphs.S) in
  let env = { host; graphs; router; follow = false } in
  let@ () = Analysis_env.run ~env in
  begin
    match router with
    | Fs tbl ->
      Hashtbl.iter
        (
          fun _ path ->
            let@ tree = Option.iter @~ Router.parse_path path in
            analyse_tree [] tree
        )
        tbl
    | Text_document tbl ->
      Hashtbl.iter
        (
          fun _ doc ->
            let@ tree = Option.iter @~ Router.parse_document doc in
            analyse_tree [] tree
        )
        tbl
    | Tree tbl ->
      Hashtbl.iter
        (fun _ tree -> analyse_tree [] tree)
        tbl
  end;
  Graphs.get_rel Edges Builtin_relation.imports
