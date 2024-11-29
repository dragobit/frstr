(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *)

open Forester_prelude
open Forester_core
open Forester_compiler
open Forester_forest

module T = Types
module EP = Eio.Path
module G = Forester_forest.Forest_graphs.Make ()

exception Impossible

type diagnostic = Reporter.diagnostic
type resource = T.content T.resource

type _ forest =
  | Raw : (iri, Lsp.Text_document.t) Hashtbl.t -> Lsp.Text_document.t forest
  | Parsed : (iri, Code.tree option * diagnostic list) Hashtbl.t -> Code.tree forest
  | Expanded :
    Expand.Env.t
    * (iri, Syn.t option * diagnostic list) Hashtbl.t ->
      Syn.t forest
  | Resources : (iri, resource option * diagnostic list) Hashtbl.t -> resource forest

type state = {
  env: Eio_unix.Stdenv.base;
  config: Config.Forest_config.t;
  foreign_paths: string list;
  units: Expand.Env.t;
  (*   should_shutdown: bool; *)
  documents: Lsp.Text_document.t forest;
  router: Router.t;
  parsed: Code.tree forest;
  expanded: Syn.t forest;
  resources: resource forest;
  graphs: (module Forest_graphs.S);
  (*   resolver: Import_graph.resolver; *)
  (*   (* forest: (module Forester_forest.Forest.S); *) *)
}

let init
    : env: Eio_unix.Stdenv.base -> config: Config.Forest_config.t -> state
  = fun ~env ~config ->
    Logs.app (fun m -> m "Initialising forest");
    let graphs = (module Forest_graphs.Make (): Forest_graphs.S) in
    let router = Router.of_tree_dirs ~host: config.host @@ Eio_util.paths_of_dirs ~env config.trees in
    let parsed = Parsed (Hashtbl.create 100) in
    let documents = Raw (Hashtbl.create 100) in
    let expanded = Expanded (Expand.Env.empty, Hashtbl.create 100) in
    let resources = Resources (Hashtbl.create 100) in
    let units = Expand.Env.empty in
    {
      foreign_paths = [];
      env;
      config;
      router;
      units;
      documents;
      parsed;
      expanded;
      resources;
      graphs
    }

let get
    : type a. iri -> a forest -> a option
  = fun iri forest ->
    match forest with
    | Raw f -> Hashtbl.find_opt f iri
    | Parsed f ->
      begin
        match Hashtbl.find_opt f iri with
        | None -> None
        | Some (parsed, _) -> parsed
      end
    | Expanded (_, f) -> Option.bind (Hashtbl.find_opt f iri) fst
    | Resources f ->
      match Hashtbl.find_opt f iri with
      | None -> None
      | Some (result, _) ->
        result

let plant
    : type a. iri -> a -> a forest -> unit
  = fun iri tree forest ->
    match forest with
    | Raw f -> Hashtbl.add f iri tree
    | Parsed f ->
      Hashtbl.add f iri (Some tree, [])
    | Expanded (_, f) ->
      Hashtbl.add f iri (Some tree, [])
    | Resources f -> Hashtbl.add f iri (Some tree, [])
    | _ -> .

let get_results : type a. a forest -> (_, a option * diagnostic list) Hashtbl.t = fun forest ->
    match forest with
    | Raw _ -> raise Impossible
    | Parsed f -> f
    | Expanded (_, f) -> f
    | Resources f -> f

let to_table : type a. a forest -> (_, a) Hashtbl.t = fun forest ->
    match forest with
    | Raw f -> f
    | Parsed f ->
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
    | Resources f ->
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
    : state ->
    (module Forester_forest.Forest.S)
  = fun forest ->
    let module P = struct let resources = Some (to_table forest.resources) end in
    let module Graphs = Forester_forest.Forest_graphs.Make () in
    (module Forester_forest.Forest.Make(Graphs)(P))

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
  | Expanded (env, _) -> env
  | Raw _ -> raise Impossible

(*  TODO: figure out nice API to deal with diagnostics *)
let get_diagnostics
    : type a. iri -> a forest -> diagnostic list
  = fun iri forest ->
    match forest with
    | Raw _ -> []
    | Parsed f ->
      Option.fold
        ~some: snd
        ~none: []
        (Hashtbl.find_opt f iri)
    | Expanded (_, f) ->
      Option.fold
        ~some: snd
        ~none: []
        (Hashtbl.find_opt f iri)
    | Resources f ->
      Option.fold
        ~some: snd
        ~none: []
        (Hashtbl.find_opt f iri)

let get_result
    : type a. iri -> a forest -> (a option * diagnostic list) option
  = fun iri forest ->
    match forest with
    | Raw _ -> None
    | Parsed f -> Hashtbl.find_opt f iri
    | Expanded (_, f) -> Hashtbl.find_opt f iri
    | Resources f -> Hashtbl.find_opt f iri

let plant_diagnostics
    : type a. iri -> (a option * diagnostic list) -> a forest -> unit
  = fun iri (res, diags) forest ->
    match forest with
    | Raw _ -> ()
    | Resources _ -> ()
    | Parsed tbl ->
      Hashtbl.add tbl iri (res, diags)
    | Expanded (_, tbl) ->
      Hashtbl.add tbl iri (res, diags)

let load
    : Eio.Fs.dir_ty EP.t list ->
    state ->
    state
  = fun tree_dirs forest ->
    Logs.app (fun m -> m "loading trees from file system");
    let host = forest.config.host in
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
          let iri = Iri_util.path_to_iri ~host source_path in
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
          plant iri tree forest.documents
      );
    let loaded = forest.documents |> to_table |> Hashtbl.length in
    Logs.app (fun m -> m "loaded %i trees" loaded);
    forest

let parse
    : ?quit_on_error: bool -> state -> state
  = fun ?(quit_on_error = true) forest ->
    let _ = quit_on_error in
    forest.documents
    |> to_table
    |> Hashtbl.iter
      (
        fun iri doc ->
          let text = Lsp.Text_document.text doc in
          let source_path = Router.resolve_iri forest.router iri in
          let parse_result =
            Result.map
              (
                fun code ->
                  Code.{
                    code;
                    addr = Option.some (iri |> Iri_util.iri_to_addr);
                    source_path
                  }
              ) @@
            Result.map_error
              (fun d -> [d]) @@
            Parse.parse_string
              ?source: (
                match source_path with
                | Some path ->
                  (* Logs.app (fun m -> m "%s" path); *)
                  Some (`File path)
                | None ->
                  let _ = assert false in
                  Logs.app (fun m -> m "no path");
                  None
              )
              text
          in
          begin
            match parse_result with
            | Error ds ->
              (* if quit_on_error then *)
              (*   begin *)
              (*     List.iter Reporter.Tty.display ds; *)
              (*     exit 1 *)
              (*   end *)
              (* else *)
              plant_diagnostics
                iri
                (None, ds)
                forest.parsed
            | Ok tree ->
              plant_diagnostics iri (Some tree, []) forest.parsed
          end;
      );
    let parsed = forest.parsed |> to_table |> Hashtbl.length in
    Logs.app (fun m -> m "parsed %i trees" parsed);
    forest

let _reparse
    : Lsp.Text_document.t ->
    state ->
    state
  = fun doc forest ->
    let text = Lsp.Text_document.text doc in
    let router = forest.router in
    let host = forest.config.host in
    let current_vertex =
      T.Iri_vertex
        (
          doc
          |> Lsp.Text_document.documentUri
          |> Iri_util.uri_to_iri ~host
        )
    in
    let source_path =
      (
        doc
        |> Lsp.Text_document.documentUri
        |> Lsp.Uri.to_path
      )
    in
    let module Graphs = (val forest.graphs) in
    let import_graph = Graphs.get_rel Paths Builtin_relation.imports in
    match Parse.parse_from
      ~source: (
        `File source_path
      )
      (`String text) with
    | Ok code ->
      let _tree =
        Code.{
          code;
          source_path = Some source_path;
          addr = Some (Iri_util.source_path_to_addr source_path)
        }
      in
      (* TODO : review graph updating*)
      let a = ref [] in
      let push e = a := e :: !a in
      let _dependents = Forest_graph.safe_pred import_graph current_vertex in
      let _dependencies =
        (* let env = { host; graph = Import_graph.create (); follow = false } in *)
        Import_graph.build ~host forest.graphs router
        |> Forest_graph.iter_edges
          (fun source _ -> push source);
        !a
      in
      Forest_graph.remove_vertex import_graph current_vertex;
      Forest_graph.add_vertex import_graph current_vertex;
      (* List.iter (fun d -> Import_graph.add_edge import_graph_orig addr d) dependents; *)
      (* List.iter (fun d -> Forest_graph.add_edge import_graph_orig d addr) dependencies; *)
      (* plant iri tree forest; *)
      forest
    | Error _d ->
      (* plant_diagnostics iri (None, [d]) forest; *)
      forest

let build_import_graph
    : state -> state
  = fun forest ->
    let host = forest.config.host in
    let graphs = forest.graphs in
    let router = forest.router in
    let import_graph = Import_graph.build ~host graphs router in
    Logs.app (fun m -> m "import graph has %i vertices" (Forest_graph.nb_vertex import_graph));
    forest

let _expand_graph
    : Forest_graph.t ->
    Router.t ->
    Syn.tree forest
  = fun graph resolver ->
    let task (vertex : _ T.vertex) ((units : Expand.exports Expand.Unit_map.t), trees) =
      match vertex with
      | T.Content_vertex _ -> units, trees
      | T.Iri_vertex iri ->
        match Router.resolve_tree resolver iri with
        | None ->
          Logs.app (fun m -> m "failed to resolve tree %a" pp_iri iri);
          units, trees
        | Some tree ->
          let new_dgs, units, syn =
            Expand.expand_tree
              ~quit_on_error: true
              units
              tree
          in
          units, (new_dgs, iri, syn) :: trees
    in
    let env, expanded_trees =
      Forest_graph.topo_fold
        task
        graph
        (Expand.Env.empty, [])
    in
    let forest =
      expanded_trees
      |> List.to_seq
      |> Seq.map (fun (diags, iri, syn) -> (iri, (Some syn, diags)))
      |> Hashtbl.of_seq
    in
    Expanded (env, forest)

let expand
    : ?quit_on_error: bool -> state -> state
  = fun ?(quit_on_error = true) forest ->
    let module Graphs = (val forest.graphs) in
    let parsed = forest.parsed in
    let import_graph = Graphs.get_rel Paths Builtin_relation.imports in
    let task (vertex : _ T.vertex) (units, (trees : (diagnostic list * string option * Syn.t) list)) =
      match vertex with
      | T.Content_vertex _ ->
        units, trees
      | T.Iri_vertex iri ->
        match get_result iri parsed with
        | None -> units, trees
        | Some (tree, dgs) ->
          match tree with
          | None ->
            units, trees
          | Some tree ->
            Logs.app (fun m -> m "expanding tree %a" Format.(pp_print_option pp_print_string) tree.addr);
            let diagnostics, units, syn =
              Expand.expand_tree
                ~quit_on_error
                units
                tree
            in
            let source_path = tree.source_path in
            units, (dgs @ diagnostics, source_path, syn) :: trees
    in
    (* TODO: update env*)
    let units, expanded_trees =
      Forest_graph.topo_fold
        task
        import_graph
        (Expand.Env.empty, [])
    in
    expanded_trees
    |> List.iter
      (
        fun (diagnostics, source_path, (syn : Syn.tree)) ->
          let@ iri = Option.iter @~ Option.map (Iri_util.path_to_iri ~host: forest.config.host) source_path in
          plant_diagnostics iri (Some syn, diagnostics) forest.expanded
      );
    let expanded = forest.expanded |> to_table |> Hashtbl.length in
    Logs.app (fun m -> m "expanded %i trees" expanded);
    { forest with units; }

let export_publication ~env (publication : Job.publication) : unit =
  let module F = Forest.Make(Forest_graphs.Make ())(struct let resources = None end) in
  let vertices = F.run_datalog_query publication.query in
  let resources =
    let@ vertex = List.filter_map @~ Vertex_set.elements vertices in
    match vertex with
    | Content_vertex _ -> None
    | Iri_vertex iri ->
      F.get_resource iri
  in
  match publication.format with
  | Json_blob ->
    let blob = Repr.to_json_string ~minify: true (T.forest_t T.content_t) resources in
    let cwd = Eio.Stdenv.cwd env in
    let dir = Eio.Path.(cwd / "publications") in
    let filename = publication.name ^ ".json" in
    Eio.Path.mkdirs ~exists_ok: true ~perm: 0o755 dir;
    Eio.Path.save
      ~create: (`Or_truncate 0o644)
      Eio.Path.(dir / filename)
      blob

let eval_all
    : state -> state
  = fun forest ->
    let host = forest.config.host in
    let expanded = to_table forest.expanded in
    let env = forest.env in
    expanded
    |> Hashtbl.iter
      (
        fun iri syn ->
          let source_path = Router.resolve_iri forest.router iri in
          let _diagnostics, Eval.{ articles; jobs } =
            Eval.eval_tree
              ~quit_on_failure: false
              ~host: forest.config.host
              ~source_path
              ~iri
              syn
          in
          articles
          |> List.iter
            (
              fun article ->
                let resource = (T.Article article) in
                match Forest.iri_for_resource resource with
                | Some iri ->
                  plant iri resource forest.resources
                | None ->
                  Logs.app (fun m -> m "failed to plant resource")
            );
          jobs
          |> List.iter
            (
              fun Range.{ value; loc } ->
                match value with
                | Job.LaTeX_to_svg { hash; source; content } ->
                  let svg = Build_latex.latex_to_svg ~env ?loc source in
                  let iri = Iri_scheme.hash_iri ~host hash in
                  let frontmatter = T.default_frontmatter ~iri () in
                  let mainmatter = content ~svg in
                  let backmatter = T.Content [] in
                  let article = T.{ frontmatter; mainmatter; backmatter } in
                  plant iri (T.Article article) forest.resources
                | Job.Publish publication ->
                  export_publication ~env publication
            )
      );
    let resources = forest.resources |> to_table |> Hashtbl.length in
    Logs.app (fun m -> m "evaluated %i trees" resources);
    forest
