(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Forester_parser

open struct
  module T = Types
end

type analysis_env = {
  follow: bool;
  forest: State.t; (* We don't touch the import graph in here.*)
  graph: Forest_graph.t;
  mutable errors: Error.t list;
}

let load_tree path =
  let content = Eio.Path.load path in
  let path_str = Eio.Path.native_exn path in
  assert (not @@ Filename.is_relative path_str);
  let uri = Lsp.Uri.of_path path_str in
  Lsp.Text_document.make ~position_encoding:`UTF8
    {textDocument = {languageId = "forester"; text = content; uri; version = 1}}

(* Only add edge if both vertices are already present*)
let add_edge g v w =
  try
    assert (Forest_graph.mem_vertex g v);
    assert (Forest_graph.mem_vertex g w);
    ok @@ Forest_graph.add_edge g v w
  with Assert_failure _ -> error @@ Error.failed_to_add_edge v w

let resolve_uri_to_code (forest : State.t) (uri : URI.t) :
    (Tree.code, Error.t list) Result.t =
  let errors, dirs =
    Pair.map_fst (List.map Error.io_error)
    @@ Eio_util.paths_of_dirs ~env:forest.env forest.config.trees
  in
  (* In principle it is possible for the user delete a folder which would
     result in some errors.*)
  assert (List.is_empty errors);
  match Forest.find_opt forest.index uri with
  | Some tree -> begin
    match Tree.to_code tree with None -> assert false | Some code -> ok code
  end
  | None -> begin
    match URI.Tbl.find_opt forest.resolver uri with
    | Some path ->
      let doc = load_tree Eio.Path.(forest.env#fs / path) in
      Result.map_error (Error.parse_error >>> List.singleton)
      @@ Parse.parse_document ~config:forest.config doc
    | None -> begin
      match Dir_scanner.find_tree dirs uri with
      | Some path ->
        let native = Eio.Path.native_exn path in
        URI.Tbl.add forest.resolver uri native;
        let doc = load_tree path in
        Result.map_error (Error.parse_error >>> List.singleton)
        @@ Parse.parse_document ~config:forest.config doc
      | None -> assert false
    end
  end

let rec analyse_tree ~env (tree : Tree.code) =
  let@ root = Option.iter @~ identity_to_uri tree.identity in
  let code = tree.nodes in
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
    Forest_graph.add_vertex env.graph dependency;
    assert (Result.is_ok @@ add_edge env.graph dependency target);
    if env.follow then begin
      match resolve_uri_to_code env.forest dep_uri with
      | Ok code -> analyse_tree ~env code
      | Error error -> env.errors <- List.append error env.errors
    end
  | Subtree (addr, nodes) ->
    let identity =
      match addr with
      | None -> Anonymous
      | Some string -> URI (URI.named_uri ~base:config.url string)
    in
    analyse_tree ~env
      {identity; origin = Subtree {parent = URI root}; nodes; timestamp = None}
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

let dependencies tree forest =
  let env =
    {forest; follow = true; graph = Forest_graph.create (); errors = []}
  in
  analyse_tree ~env tree;
  env.graph

let fixup (tree : Tree.code) (forest : State.t) =
  Logs.debug (fun m -> m "updating imports for %a" pp_identity tree.identity);
  let graph = forest.import_graph in
  match tree.identity with
  | Anonymous -> assert false
  | URI uri ->
    let this_vertex = T.Uri_vertex uri in
    let old_deps =
      Vertex_set.of_list
      @@ Forest_graph.immediate_dependencies graph this_vertex
    in
    let new_deps =
      let env = {forest; follow = false; graph; errors = []} in
      begin
        analyse_tree ~env tree;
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
  State.get_all_code ~forest:env.forest |> Seq.iter (analyse_tree ~env);
  (env.errors, env.graph)
