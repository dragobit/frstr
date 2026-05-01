(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core

open struct
  module T = Types
end

type analysis_env = {
  follow: bool;
  forest: State.t; (* We don't touch the import graph in here.*)
  graph: Forest_graph.t;
  mutable errors: Error.t list;
}

(* Only add edge if both vertices are already present*)
let add_edge g v w =
  try
    assert (Forest_graph.mem_vertex g v);
    assert (Forest_graph.mem_vertex g w);
    ok @@ Forest_graph.add_edge g v w
  with Assert_failure _ -> error @@ Error.failed_to_add_edge v w

let add_vertex ~env ~range v =
  let uri = Option.get @@ Vertex.uri_of_vertex v in
  try
    assert (Forest.mem env.forest.index uri);
    ok @@ Forest_graph.add_vertex env.graph v
  with Assert_failure _ -> error @@ Error.failed_to_add_vertex ~range uri

let rec analyse_tree ~env ~uri code =
  let@ root = Option.iter @~ uri in
  Forest_graph.add_vertex env.graph (T.Uri_vertex root);
  analyse_code ~env ~root code

and analyse_code ~env ~root (code : Code.t) =
  List.iter (analyse_node ~env ~root) code

and analyse_node ~env ~root (node : Code.node Range.located) : unit =
  let config = env.forest.config in
  match node.value with
  | Import (_, dep) ->
    let dep_uri = URI.named_uri ~base:config.url dep in
    let dependency = T.Uri_vertex dep_uri in
    let target = T.Uri_vertex root in
    begin match add_vertex ~env ~range:node.range dependency with
    | Ok () -> begin
      match add_edge env.graph dependency target with
      | Ok () -> ()
      | Error e -> env.errors <- e :: env.errors
    end
    | Error e -> env.errors <- e :: env.errors
    end;
    if env.follow then begin
      match State.get_code ~forest:env.forest dep_uri with
      | Some code ->
        analyse_tree ~env ~uri:(Some dep_uri) Tree.Parsed.(nodes code)
      | None -> assert false
    end
  | Subtree (addr, nodes) ->
    let uri = Option.map (URI.named_uri ~base:config.url) addr in
    analyse_tree ~env ~uri nodes
  | Scope code
  | Namespace (_, code)
  | Group (_, code)
  | Math (_, code)
  | Let (_, _, code)
  | Fun (_, code)
  | Def (_, _, code) ->
    analyse_code ~env ~root code
  | Object {methods; _} | Patch {methods; _} ->
    let@ _, code = List.iter @~ methods in
    analyse_code ~env ~root code
  | Dx_prop (rel, args) ->
    analyse_code ~env ~root rel;
    List.iter (analyse_code ~env ~root) args
  | Dx_sequent (concl, premises) ->
    analyse_code ~env ~root concl;
    List.iter (analyse_code ~env ~root) premises
  | Dx_query (_, positives, negatives) ->
    List.iter (analyse_code ~env ~root) positives;
    List.iter (analyse_code ~env ~root) negatives
  | Text _ | Hash_ident _
  | Xml_ident (_, _)
  | Verbatim _ | Ident _ | Open _
  | Put (_, _)
  | Default (_, _)
  | Get _
  | Decl_xmlns (_, _)
  | Call (_, _)
  | Alloc _ | Dx_var _ | Dx_const_content _ | Dx_const_uri _ | Comment _
  | Error _ ->
    ()

let dependencies ~uri tree forest =
  let env =
    {forest; follow = true; graph = Forest_graph.create (); errors = []}
  in
  analyse_tree ~env ~uri tree;
  env.graph

let fixup ~uri (tree : Tree.(parsed tree)) (forest : State.t) =
  Logs.debug (fun m -> m "updating imports for %a" URI.pp uri);
  let graph = forest.import_graph in
  let this_vertex = T.Uri_vertex uri in
  let old_deps =
    Vertex_set.of_list @@ Forest_graph.immediate_dependencies graph this_vertex
  in
  let new_deps =
    let env = {forest; follow = false; graph; errors = []} in
    begin
      analyse_tree ~env ~uri:(Some uri) Tree.Parsed.(nodes tree);
      Vertex_set.of_list
      @@ Forest_graph.immediate_dependencies env.graph this_vertex
    end
  in
  let unchanged_deps = Vertex_set.inter new_deps old_deps in
  let added_deps = Vertex_set.diff new_deps unchanged_deps in
  let removed_deps = Vertex_set.diff old_deps unchanged_deps in
  Logs.debug (fun m ->
      m "added %d dependencies" (Vertex_set.cardinal added_deps));
  Logs.debug (fun m ->
      m "removed %d dependencies" (Vertex_set.cardinal removed_deps));
  Vertex_set.iter
    (fun v -> Forest_graph.remove_edge graph v this_vertex)
    removed_deps;
  Vertex_set.iter
    (fun v -> Forest_graph.add_edge graph v this_vertex)
    added_deps

let _minimal_dependency_graph : addr:URI.t -> Forest_graph.t =
 fun ~addr ->
  let dep_graph = Forest_graph.create () in
  let rec run v =
    Forest_graph.iter_succ
      (fun w ->
        Forest_graph.add_edge dep_graph v w;
        run w)
      dep_graph v
  in
  run (T.Uri_vertex addr);
  dep_graph

let build forest =
  let env =
    {forest; follow = false; graph = Forest_graph.create (); errors = []}
  in
  let code = State.get_all_code ~forest:env.forest in
  Logs.debug (fun m -> m "imports: got %i parsed trees" List.(length code));
  code
  |> List.iter (fun (uri, code) ->
      analyse_tree ~uri:(Some uri) ~env Tree.Parsed.(nodes code));
  (env.errors, env.graph)
