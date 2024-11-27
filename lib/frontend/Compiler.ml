(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *)

open Forester_core
open Forester_compiler
open Forester_forest

module T = Types
module EP = Eio.Path
module G = Forester_forest.Forest_graphs.Make ()

exception Impossible

type diagnostic = Reporter.diagnostic

type _ forest =
  | Raw : (iri, Lsp.Text_document.t) Hashtbl.t -> Lsp.Text_document.t forest
  | Parsed : string * Import_graph.t * (iri, Code.tree option * diagnostic list) Hashtbl.t -> Code.tree forest
  | Expanded :
    Expand.Env.t
    * (iri, Syn.t option * diagnostic list) Hashtbl.t ->
      Syn.t forest
  | Final : (iri, Eval.result option * diagnostic list) Hashtbl.t -> Eval.result forest

let resolver_of_tree_dirs ~host tree_dirs : Import_graph.resolver =
  let tbl =
    tree_dirs
    |> Forest_scanner.scan_directories
    |> Seq.map
      (
        fun path ->
          let iri =
            path
            |> Eio.Path.native_exn
            |> Unix.realpath
            |> Util.path_to_iri ~host
          in
          (iri, path)
      )
    |> Hashtbl.of_seq
  in
  Fs tbl

let get
    : type a. iri -> a forest -> a option
  = fun iri forest ->
    match forest with
    | Raw f -> Hashtbl.find_opt f iri
    | Parsed (_, _, f) ->
      begin
        match Hashtbl.find_opt f iri with
        | None -> None
        | Some (parsed, _) -> parsed
      end
    | Expanded (_, f) -> Option.bind (Hashtbl.find_opt f iri) fst
    | Final f ->
      match Hashtbl.find_opt f iri with
      | None -> None
      | Some (result, _) ->
        result

let resolve
    : type a. host:
    string ->
    Lsp.Uri.t ->
    a forest ->
    a option
  = fun ~host uri forest ->
    let iri = Util.uri_to_iri ~host uri in
    get iri forest

let graph : Code.tree forest -> Import_graph.t = function
  | Parsed (_, g, _) -> g
  | Raw _ -> assert false

let get_results : type a. a forest -> (_, a option * diagnostic list) Hashtbl.t = fun forest ->
    match forest with
    | Raw _ -> raise Impossible
    | Parsed (_, _, f) -> f
    | Expanded (_, f) -> f
    | Final f -> f

let to_table : type a. a forest -> (_, a) Hashtbl.t = fun forest ->
    match forest with
    | Raw f -> f
    | Parsed (_, _, f) ->
      let t = Hashtbl.create (Hashtbl.length f) in
      Hashtbl.iter
        (
          fun uri (tree, _) ->
            match tree with
            | None -> ()
            | Some tree ->
              Hashtbl.add t uri tree
        )
        f;
      t
    | Expanded (_, f) ->
      let t = Hashtbl.create (Hashtbl.length f) in
      Hashtbl.iter
        (
          fun uri (tree, _) ->
            match tree with
            | None -> ()
            | Some tree ->
              Hashtbl.add t uri tree
        )
        f;
      t
    | Final f ->
      let t = Hashtbl.create (Hashtbl.length f) in
      Hashtbl.iter
        (
          fun uri (tree, _) ->
            match tree with
            | None -> ()
            | Some tree ->
              Hashtbl.add t uri tree
        )
        f;
      t

let to_legacy_forest
    : Eval.result forest ->
    (module Forester_forest.Forest.S)
  = fun forest ->
    let resources =
      forest
      |> to_table
      |> Hashtbl.to_seq
      |> Seq.concat_map
        (
          fun (_, result) ->
            Eval.(result.articles)
            |> List.filter_map
              (
                fun article ->
                  match T.(article.frontmatter.iri) with
                  | Some iri ->
                    Some (iri, T.Article article)
                  | None -> None
              )
            |> List.to_seq
        )
      |> Hashtbl.of_seq
    in
    let module P = struct let resources = Some resources end in
    let module Graphs = Forester_forest.Forest_graphs.Make () in
    (module Forester_forest.Forest.Make(Graphs)(P))

let host
    : Code.tree forest -> string
  = fun forest ->
    match forest with
    | Raw _ -> raise Impossible
    | Parsed (host, _, _) -> host

let tbl_to_resolver uris =
  uris
  |> Hashtbl.to_seq
  |> Seq.map
    (
      fun (iri, doc) ->
        (iri, Lsp.Text_document.documentUri doc)
    )
  |> Hashtbl.of_seq

let make_resolver
    : Lsp.Text_document.t forest ->
    (iri, Lsp.Uri.t) Hashtbl.t
  = fun forest ->
    forest
    |> to_table
    |> tbl_to_resolver

let units
    : Syn.tree forest -> Expand.exports Expand.Unit_map.t
  = function
  | Raw _ -> raise Impossible
  | Expanded (env, _) -> env

(*  TODO: figure out nice API to deal with diagnostics *)
let get_diagnostics
    : type a. iri -> a forest -> diagnostic list
  = fun iri forest ->
    match forest with
    | Raw _ -> []
    | Parsed (_, _, f) ->
      Option.fold
        ~some: snd
        ~none: []
        (Hashtbl.find_opt f iri)
    | Expanded (_, f) ->
      Option.fold
        ~some: snd
        ~none: []
        (Hashtbl.find_opt f iri)
    | Final f ->
      Option.fold
        ~some: snd
        ~none: []
        (Hashtbl.find_opt f iri)

let get_result
    : type a. iri -> a forest -> (a option * diagnostic list) option
  = fun iri forest ->
    match forest with
    | Raw _ -> None
    | Parsed (_, _, f) -> Hashtbl.find_opt f iri
    | Expanded (_, f) -> Hashtbl.find_opt f iri
    | Final f -> Hashtbl.find_opt f iri

let plant
    : type a. iri -> a -> a forest -> unit
  = fun iri tree forest ->
    match forest with
    | Raw f -> Hashtbl.add f iri tree
    | Parsed (_, _, f) ->
      Hashtbl.add f iri (Some tree, [])
    | Expanded (_, f) ->
      Hashtbl.add f iri (Some tree, [])
    | Final f -> Hashtbl.add f iri (Some tree, [])
    | _ -> .

let plant_diagnostics
    : type a. iri -> (a option * diagnostic list) -> a forest -> unit
  = fun iri (res, diags) forest ->
    match forest with
    | Raw _ -> ()
    | Final _ -> ()
    | Parsed (_, _, tbl) ->
      Hashtbl.add tbl iri (res, diags)
    | Expanded (_, tbl) ->
      Hashtbl.add tbl iri (res, diags)

let load
    : host: string ->
    Eio.Fs.dir_ty EP.t list ->
    Lsp.Text_document.t forest
  = fun ~host tree_dirs ->
    let forest =
      Hashtbl.create
        1000
    in
    tree_dirs
    |> Forest_scanner.scan_directories
    |> Seq.iter
      (
        fun path ->
          (* WARNING: using realpath. This is necessary because later on,
             the client will send notifications using the absolute path of
             a file.*)
          let source_path = EP.native_exn path |> Unix.realpath in
          let content = EP.load path in
          let uri = source_path |> Lsp.Uri.of_path in
          let iri = Util.path_to_iri ~host source_path in
          let tree =
            Lsp.Text_document.make
              ~position_encoding: `UTF8
              {
                textDocument =
                {
                  languageId = "forester";
                  text = content;
                  uri = uri;
                  version = 1
                }
              }
          in
          Hashtbl.add forest iri tree
      );
    Raw forest

let parse
    : host: string -> Lsp.Text_document.t forest -> Code.tree forest
  = fun ~host raw_forest ->
    let raw = to_table raw_forest in
    let parsed = Hashtbl.create (Hashtbl.length raw) in
    raw
    |> Hashtbl.iter
      (
        fun iri doc ->
          let text = Lsp.Text_document.text doc in
          let parse_result =
            Result.map
              (
                fun code ->
                  Code.{
                    code;
                    addr = Option.some (iri |> Util.iri_to_addr);
                    source_path = Option.some (iri |> Iri.to_string);
                  }
              ) @@
            Result.map_error
              (fun d -> [d]) @@
            Parse.parse_string ~source: (`File (Iri.to_string iri)) text
          in
          begin
            match parse_result with
            | Error ds -> Hashtbl.add parsed iri (None, ds)
            | Ok tree ->
              Hashtbl.add parsed iri (Some tree, [])
          end;
      );
    let graph =
      Import_graph.of_list ~host @@
        (
          parsed
          |> Hashtbl.to_seq_values
          |> Seq.filter_map fst
          |> List.of_seq
        )
    in
    Parsed (host, graph, parsed)

let reparse
    : host: string ->
    Lsp.Text_document.t ->
    Code.tree forest ->
    Code.tree forest
  = fun ~host doc forest ->
    let import_graph_orig = graph forest in
    let uri =
      Lsp.Text_document.documentUri doc
    in
    let iri = Util.uri_to_iri ~host uri in
    let addr = Util.uri_to_addr uri in
    let dependents =
      Import_graph.dependents
        import_graph_orig
        addr
    in
    let text = Lsp.Text_document.text doc in
    let source_path = doc |> Lsp.Text_document.documentUri |> Lsp.Uri.to_path in
    match Parse.parse_from
      ~source: (`File source_path)
      (`String text) with
    | Ok code ->
      let tree =
        Code.{
          code;
          source_path = Some source_path;
          addr = Some (Util.source_path_to_addr source_path)
        }
      in
      let resolver : Import_graph.resolver =
        let tbl =
          forest
          |> to_table
          |> Hashtbl.to_seq
          |> Seq.map
            (fun (uri, tree) -> (uri, tree))
          |> Hashtbl.of_seq
        in
        Import_graph.Tree tbl
      in
      let a = ref [] in
      let push e = a := e :: !a in
      let dependencies =
        (* let env = { host; graph = Import_graph.create (); follow = false } in *)
        Import_graph.build ~host ~tree resolver
        |> Import_graph.iter_edges
          (fun source _ -> push source);
        !a
      in
      let addr = Util.uri_to_addr uri in
      Import_graph.remove_vertex import_graph_orig addr;
      Import_graph.add_vertex import_graph_orig addr;
      List.iter (fun d -> Import_graph.add_edge import_graph_orig addr d) dependents;
      List.iter (fun d -> Import_graph.add_edge import_graph_orig d addr) dependencies;
      let tree = Code.{ code; addr = Some addr; source_path = Some (Lsp.Uri.to_path uri) } in
      plant iri tree forest;
      forest
    | Error d ->
      plant_diagnostics iri (None, [d]) forest;
      forest

let expand_graph
    : host: string ->
    Import_graph.t ->
    Import_graph.resolver ->
    Syn.tree forest
  = fun ~host graph resolver ->
    let task (addr : string) ((units : Expand.exports Expand.Unit_map.t), trees) =
      let iri = Iri_scheme.user_iri ~host addr in
      match Import_graph.resolve_tree resolver iri with
      | None -> units, trees
      (* | Some (tree, dgs) -> *)
      (*   match tree with *)
      (*   | None -> units, trees *)
      | Some tree ->
        let _new_dgs, units, syn =
          Expand.expand_tree
            ~quit_on_failure: false
            units
            tree
        in
        units, ([], iri, syn) :: trees
    in
    let env, expanded_trees =
      Import_graph.topo_fold
        task
        graph
        (Expand.Env.empty, [])
    in
    let forest =
      expanded_trees |> List.to_seq
      |> Seq.map (fun (_, iri, syn) -> (iri, (Some syn, [])))
      |> Hashtbl.of_seq
    in
    Expanded (env, forest)

let expand
    : host: string ->
    Code.tree forest ->
    Syn.tree forest
  = fun ~host parsed_forest ->
    let forest
        : (iri, (Syn.tree option * diagnostic list)) Hashtbl.t
      =
      Hashtbl.create 100
    in
    let import_graph = graph parsed_forest in
    let task (addr : string) ((units : Expand.exports Expand.Unit_map.t), trees) =
      let iri = Iri_scheme.user_iri ~host addr in
      match get_result iri parsed_forest with
      | None -> units, trees
      | Some (tree, dgs) ->
        match tree with
        | None -> units, trees
        | Some tree ->
          let new_dgs, units, syn =
            Expand.expand_tree
              ~quit_on_failure: false
              units
              tree
          in
          units, (dgs @ new_dgs, iri, syn) :: trees
    in
    let env, expanded_trees =
      Import_graph.topo_fold
        task
        import_graph
        (Expand.Env.empty, [])
    in
    List.iter
      (
        fun (diagnostics, iri, (syn : Syn.tree)) ->
          Hashtbl.add forest iri (Some syn, diagnostics)
      )
      expanded_trees;
    Expanded (env, forest)

let eval_all
    : host: string -> Syn.tree forest -> Eval.result forest
  = fun ~host forest ->
    let f = to_table forest in
    let tbl = Hashtbl.create 1000 in
    Hashtbl.iter
      (
        fun iri syn ->
          let source_path = Option.Some (Iri.to_string iri) in
          (* let iri = Util.path_to_iri ~host (Lsp.Uri.to_path uri) in *)
          let diangostics, result = Eval.eval_tree ~quit_on_failure: false ~host ~source_path ~iri syn in
          Hashtbl.add tbl iri (Some result, diangostics)
      )
      f;
    Final tbl

let eval
    : host: string -> iri -> Syn.tree forest -> diagnostic list * Eval.result option
  = fun ~host iri forest ->
    match get iri forest with
    | None -> [], None
    | Some syn ->
      (* Should I use to_uri or to_string?*)
      let source_path = Option.Some (Iri.to_uri iri) in
      let a, b = Eval.eval_tree ~quit_on_failure: false ~host ~source_path ~iri syn in
      a, Some b
