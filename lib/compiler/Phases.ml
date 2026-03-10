(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *)

open Forester_core
open Message

module EP = Eio.Path

open Result.Syntax

open struct
  module T = Types
end

open State.Syntax

let guess_uri (d : 'a Diagnostic.t) =
  match d with
  | {labels; _} -> (
    match labels with
    | {range; _} :: _ -> begin
      match Range.source range with
      | `File filename -> Some (Lsp.Uri.of_path filename)
      | `Reader _ -> None
      | `String _ -> None
    end
    | _ -> None)

let load (tree_dir : Eio.Fs.dir_ty Eio.Path.t) =
  Dir_scanner.scan_directory tree_dir |> Seq.map Imports.load_tree

let parse (forest : State.t) =
  let trees = forest.index |> URI.Tbl.to_seq_values |> List.of_seq in
  let results =
    let@ tree = List.filter_map @~ trees in
    match tree with
    | Document doc -> Some (Parse.parse_document ~config:forest.config doc)
    | Parsed _ | Expanded _ | Resource _ -> None
  in
  let@ result = List.partition_map @~ results in
  match result with Ok t -> Right t | Error d -> Left d

let reparse (doc : Lsp.Text_document.t) (forest : State.t) =
  Logs.debug (fun m -> m "reparsing");
  let uri =
    URI_scheme.lsp_uri_to_uri ~base:forest.config.url
    @@ Lsp.Text_document.documentUri doc
  in
  begin match Parse.parse_document ~config:forest.config doc with
  | Ok code ->
    forest.={uri} <- Parsed code;
    Imports.fixup code forest
  | Error d -> forest.?{uri} <- [d]
  end;
  forest

let build_import_graph ~(forest : State.t) : _ * _ = Imports.build forest

let expand (forest : State.t) = Expand.expand_tree ~forest

let expand_all (forest : State.t) =
  let diagnostics = ref [] in
  let task vertex =
    match vertex with
    | T.Content_vertex _ -> assert false
    | T.Uri_vertex uri -> (
      match forest.={uri} with
      | None -> ()
      | Some tree -> (
        match Tree.to_code tree with
        | Some tree ->
          let expanded, errors = Expand.expand_tree ~forest tree in
          diagnostics := errors @ !diagnostics;
          forest.={uri} <- Expanded expanded;
          forest.?{uri} <- errors
        | None ->
          Logs.debug (fun m -> m "expanding: no source code for %a" URI.pp uri);
          assert false))
  in
  Forest_graph.topo_iter task forest.import_graph;
  !diagnostics

open Result.Syntax

let run_jobs (forest : State.t) jobs =
  Logs.debug (fun m -> m "Running %d jobs" (List.length jobs));
  (* All resources induced by LaTeX jobs must be planted prior to publication
     export. *)
  let resources_to_plant =
    let@ Range.{value; range} = Eio.Fiber.List.map ~max_fibers:20 @~ jobs in
    let range = Option.get range in
    match value with
    | Job.LaTeX_to_svg job ->
      let* svg = Build_latex.latex_to_svg ~env:forest.env ~range job.source in
      let uri = Job.uri_for_latex_to_svg_job ~base:forest.config.url job in
      Ok (T.Asset {uri; content = svg})
    | Job.Syndicate syndication -> Ok (T.Syndication syndication)
  in
  begin
    (* It is probably not save to plant the articles in parallel, so this is
       done sequentially! *)
    let@ result = List.iter @~ resources_to_plant in
    match result with
    | Ok resource -> State.plant_resource ~forest resource
    | Error diagnostic -> (
      match guess_uri diagnostic with
      | None -> ()
      | Some lsp_uri ->
        let uri = Tree.of_lsp_uri ~base:forest.config.url lsp_uri in
        forest.?{uri} <- [diagnostic])
  end

let eval (forest : State.t) : error list * Eval.eval_result list =
  let trees =
    List.of_seq
    @@ Seq.filter Tree.is_expanded State.(get_all_unevaluated ~forest)
  in
  let@ tree = List_util.error_partition @~ trees in
  let tree = Option.get @@ Tree.to_syn tree in
  match identity_to_uri tree.identity with
  | None ->
    error
    @@ Grace.Diagnostic.createf Error ~code:Internal_error
         "can't evaluate a tree with no URI"
  | Some uri ->
    let source_path =
      if forest.dev then URI.Tbl.find_opt forest.resolver uri else None
    in
    Eval.eval_tree ~config:forest.config ~source_path ~uri tree.nodes

let eval_only (uri : URI.t) (forest : State.t) =
  match forest.={uri} with
  | None -> assert false
  | Some (Document _) -> assert false
  | Some (Parsed _) | Some (Resource _) -> assert false
  | Some (Expanded expanded) -> (
    let source_path =
      if forest.dev then URI.Tbl.find_opt forest.resolver uri else None
    in
    (* TODO: run jobs. *)
    match
      Eval.eval_tree ~config:forest.config ~source_path ~uri expanded.nodes
    with
    | Ok {articles; _} ->
      begin
        let@ article = List.iter @~ articles in
        State.plant_resource ~forest (Article article)
      end;
      ok ()
    | Error e -> error e)

let check_status _uri (forest : State.t) =
  match forest with {dependency_cache = _; _} -> (forest, None)

let implant ~(forest : State.t) (foreign : Config.foreign) =
  let* path = Eio_util.path_of_file ~env:forest.env foreign.path in
  let path_str = EP.native_exn path in
  let* blob =
    try ok (EP.load path)
    with _ ->
      error
      @@ Grace.Diagnostic.createf Error ~code:IO_error
           "Could not read foreign forest blob at `%s`" path_str
  in
  match Repr.of_json_string (T.forest_t T.content_t) blob with
  | Ok foreign_forest ->
    begin
      let@ r = List.iter @~ foreign_forest in
      State.plant_resource ~forest ~route_locally:foreign.route_locally
        ~include_in_manifest:foreign.include_in_manifest r
    end;
    ok ()
  | Error (`Msg err) ->
    error
    @@ Grace.Diagnostic.createf Error ~code:Parse_error
         "Could not parse foreign forest blob: %s" err
  | exception exn ->
    error
    @@ Grace.Diagnostic.createf Error ~code:Parse_error
         "Encountered unknown error while decoding foreign forest blob: %s"
         (Printexc.to_string exn)

let implant_foreign ~(forest : State.t) : _ =
  Logs.debug (fun m ->
      m "implanting %i foreign forests" (List.length forest.config.foreign));
  let@ foreign = List.filter_map @~ forest.config.foreign in
  implant ~forest foreign |> function Ok () -> None | Error e -> Some e
