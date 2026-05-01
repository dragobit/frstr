(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *)

open Forester_core
open Forester_parser
open State.Syntax

open struct
  module T = Types
  module EP = Eio.Path
end

let guess_uri (d : Range.t) =
  match Range.source d with
  | `File filename -> Some (Lsp.Uri.of_path filename)
  | `Reader _ -> assert false
  | `String {name; _} -> Option.map Lsp.Uri.of_path name

let load_tree path : Tree.(loaded tree) =
  let content = Eio.Path.load path in
  let path_str = Eio.Path.native_exn path in
  assert (not @@ Filename.is_relative path_str);
  let uri = Lsp.Uri.of_path path_str in
  let doc =
    Lsp.Text_document.make ~position_encoding:`UTF8
      {
        textDocument =
          {languageId = "forester"; text = content; uri; version = 1};
      }
  in
  Tree.Loaded.create ~source:(`File path_str) doc

let load (tree_dir : Eio.Fs.dir_ty Eio.Path.t) =
  Dir_scanner.scan_directory tree_dir |> Seq.map load_tree

let load_configured_dirs ~(forest : State.t) =
  let env = State.env forest in
  let config = State.config forest in
  let base = config.url in
  let errors, paths = Eio_util.paths_of_dirs ~env config.trees in
  (* Config validation prevents errors from happening at this stage *)
  assert (List.is_empty errors);
  let@ tree_dir = List.iter @~ paths in
  assert (Eio.Path.is_directory tree_dir);
  let@ tree = Seq.iter @~ load tree_dir in
  let lsp_uri = Tree.Loaded.uri tree in
  let uri = URI.of_lsp_uri ~base lsp_uri in
  forest.={uri} <- Tree tree

let parse (forest : State.t) uri =
  let open Action in
  Option.bind forest.={uri} Tree.document
  |> Option.fold
       ~some:begin fun tree ->
         match Parse.parse_document tree with
         | Ok code ->
           forest.={uri} <- Tree code;
           forest.?{uri} <- [];
           Imports.fixup ~uri code forest;
           Expand uri
         | Error parse_error ->
           let errors = [Error.parse_error parse_error] in
           forest.?{uri} <- errors;
           report ~errors ~and_then:Done
       end
       ~none:begin match State.get_code ~forest uri with
       | Some code ->
         Imports.fixup ~uri code forest;
         forest.={uri} <- Tree code;
         Expand uri
       | None -> assert false
       end

let parse_all (forest : State.t) =
  let documents = State.get_all_unparsed ~forest in
  Logs.debug (fun m -> m "parse: got %i documents" List.(length documents));
  let@ uri, document = List.filter_map @~ documents in
  match Parse.parse_document document with
  | Ok tree -> begin
    forest.={uri} <- Tree tree;
    URI.Tbl.remove forest.diagnostics uri;
    None
  end
  | Error error ->
    forest.?{uri} <- [Error.parse_error error];
    Some (Error.parse_error error)

let reparse (doc : Lsp.Text_document.t) (forest : State.t) =
  Logs.debug (fun m -> m "reparsing");
  let uri =
    URI.of_lsp_uri ~base:forest.config.url @@ Lsp.Text_document.documentUri doc
  in
  begin match Parse.parse_document doc with
  | Ok code ->
    forest.={uri} <- Tree code;
    Imports.fixup ~uri code forest
  | Error d -> forest.?{uri} <- [Error.parse_error d]
  end

let build_import_graph ~(forest : State.t) : Error.t list * _ =
  let errors, graph = Imports.build forest in
  (errors, graph)

let expand (forest : State.t) = Expand.expand_tree ~forest

let expand_all (forest : State.t) =
  let diagnostics = ref [] in
  let task vertex =
    match vertex with
    | T.Content_vertex _ -> assert false
    | T.Uri_vertex uri -> begin
      match forest.={uri} with
      | None -> assert false
      | Some tree -> begin
        match Tree.code tree with
        | Some tree ->
          let expanded, errors = Expand.expand_tree ~forest tree in
          diagnostics := errors @ !diagnostics;
          forest.={uri} <- Tree expanded;
          forest.?{uri} <- errors
        | None ->
          Logs.debug (fun m -> m "expanding: no source code for %a" URI.pp uri);
          assert false
      end
    end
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
      ok (T.Asset {uri; content = svg})
    | Job.Syndicate syndication -> ok (T.Syndication syndication)
  in
  begin
    (* It is probably not save to plant the articles in parallel, so this is
       done sequentially! *)
    let@ result = List.iter @~ resources_to_plant in
    match result with
    | Ok resource -> State.plant_resource ~forest resource
    | Error tex_error -> begin
      match guess_uri (Error.tex_range tex_error) with
      | None -> assert false
      | Some uri ->
        let uri = URI.of_lsp_uri ~base:forest.config.url uri in
        forest.?{uri} <- [Error.of_tex_error tex_error]
    end
  end

let organize results =
  let open List in
  Pair.map_fst (split >>> Pair.map concat concat)
  @@ Pair.map
       (filter_map (function
         | None -> None
         | Some Eval.{articles; jobs} -> Some (articles, jobs)))
       concat
  @@ split results

let eval (forest : State.t) =
  let config = State.config forest in
  let (articles, jobs), errors =
    let expanded = State.get_all_expanded ~forest in
    Logs.debug (fun m ->
        m "eval: got %i expanded trees " List.(length expanded));
    organize
    @@
    let@ uri, tree = List.map @~ expanded in
    let source_path =
      if State.dev forest then Option.bind forest.={uri} Tree.path else None
    in
    Eval.(eval_tree ~config ~source_path ~uri tree)
  in
  let () =
    let@ article = List.iter @~ articles in
    State.plant_resource ~forest T.(Article article)
  in
  (jobs, errors)

let eval_only (uri : URI.t) (forest : State.t) =
  let config = State.config forest in
  match forest.={uri} with
  | None -> assert false
  | Some (Tree ({phase; _} as t)) -> begin
    match phase with
    | Loaded | Parsed | Evaluated -> assert false
    | Expanded -> begin
      let source_path =
        if State.dev forest then Option.bind forest.={uri} Tree.path else None
      in
      let result, errors = Eval.eval_tree ~config ~source_path ~uri t in
      forest.?{uri} <- errors;
      match result with
      | None -> (errors, [])
      | Some {articles; jobs} ->
        let () =
          let@ article = List.iter @~ articles in
          State.plant_resource ~forest (Article article)
        in
        (errors, jobs)
    end
  end

let plant_assets ~(forest : State.t) =
  (* TODO: We really only need to plant the assets that are referred to (look
       for calls to Asset_router.uri_of_asset).*)
  let errors, paths =
    Eio_util.paths_of_dirs ~env:forest.env forest.config.assets
  in
  (* Config validation prevents errors from happening at this stage *)
  assert (List.length errors = 0);
  let paths = Dir_scanner.scan_asset_directories paths in
  Logs.debug (fun m -> m "planting %i assets" (Seq.length paths));
  let module EP = Eio.Path in
  let@ path = Eio.Fiber.List.iter ~max_fibers:20 @~ List.of_seq paths in
  let content = EP.load path in
  let source_path = EP.native_exn path in
  match Asset_router.install ~config:forest.config ~source_path ~content with
  | Error _ -> failwith "handle asset router install failure"
  | Ok uri ->
    Logs.debug (fun m -> m "Installed %s at %a" source_path URI.pp uri);
    State.plant_resource ~forest (T.Asset {uri; content})

let implant ~(forest : State.t) (foreign : Config.foreign) =
  let* path =
    Result.map_error Error.io_error
    @@ Eio_util.path_of_file ~env:forest.env foreign.path
  in
  let path_str = EP.native_exn path in
  let* blob =
    try ok (EP.load path)
    with _ -> error @@ Error.failed_to_load_foreign_blob path_str
  in
  match Repr.of_json_string (T.forest_t T.content_t) blob with
  | Ok foreign_forest ->
    begin
      let@ r = List.iter @~ foreign_forest in
      State.plant_resource ~forest ~route_locally:foreign.route_locally
        ~include_in_manifest:foreign.include_in_manifest r
    end;
    ok ()
  | Error (`Msg err) -> error @@ Error.failed_to_parse_foreign_blob err
  | exception exn ->
    let msg = Printexc.to_string exn in
    error @@ Error.unknown_error msg

let implant_foreign ~(forest : State.t) : _ =
  Logs.debug (fun m ->
      m "implanting %i foreign forests" (List.length forest.config.foreign));
  let@ foreign = List.filter_map @~ forest.config.foreign in
  implant ~forest foreign |> function Ok () -> None | Error e -> Some e

let render _forest = []
