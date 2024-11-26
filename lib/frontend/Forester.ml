(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_prelude
open Forester_core
open Forester_forest
open Forester_compiler

module M = Iri_map
module T = Types
module F = Forest.Make(Forest_graphs.Make ())(struct let resources = None end)
module FU = Forest_util.Make(F)
module PT = Plain_text_client.Make(F)(Plain_text_client.Default_params)

module C = T.Comparators(PT)
module EP = Eio.Path

type env = Eio_unix.Stdenv.base
type dir = Eio.Fs.dir_ty EP.t

type format = JSON | HTML | XML

let (let*) = Option.bind

let output_dir_name = "output"

let create_tree ~env ~prefix ~template ~mode ~config =
  let addrs =
    let@ article = List.filter_map @~ FU.get_all_articles () in
    let@ iri = Option.bind article.frontmatter.iri in
    let (Absolute path | Relative path) = Iri.path iri in
    match List.rev path with
    | name :: _ ->
      let* path = article.frontmatter.source_path in
      Some (name, path)
    | _ -> None
  in
  let next, next_dir = Iri_util.next_addr addrs ~prefix ~mode ~config in
  let fname = next ^ ".tree" in
  let now = Human_datetime.now () in
  let template_content =
    match template with
    | None -> ""
    | Some name -> EP.load EP.(Eio.Stdenv.cwd env / "templates" / (name ^ ".tree"))
  in
  let body = Format.asprintf "\\date{%a}\n" Human_datetime.pp now in
  let create = `Exclusive 0o644 in
  let path = EP.(env#fs / next_dir / fname) in
  EP.save ~create path @@ body ^ template_content;
  EP.native_exn path

let complete ~host prefix =
  let@ article = Seq.filter_map @~ List.to_seq @@ FU.get_all_articles () in
  let@ iri = Option.bind article.frontmatter.iri in
  let@ iri = Option.bind @@ Option_util.guard Iri_scheme.is_named_iri iri in
  let iri = Iri_scheme.relativise_iri ~host iri in
  let@ title = Option.bind article.frontmatter.title in
  let title = Format.asprintf "%a" PT.pp_content title in
  if String.starts_with ~prefix title then
    Some (iri, title)
  else
    None

let is_hidden_file fname =
  String.starts_with ~prefix: "." fname

let copy_contents_of_dir ~env dir =
  let cwd = Eio.Stdenv.cwd env in
  let@ fname = List.iter @~ EP.read_dir dir in
  if not @@ is_hidden_file fname then
    let path = EP.(dir / fname) in
    let source = EP.native_exn path in
    Eio_util.copy_to_dir ~env ~cwd ~source ~dest_dir: output_dir_name

let parse_trees_in_dirs ~dev ?(ignore_malformed = false) dirs =
  let@ () = Reporter.profile "Parse trees" in
  let@ fp = List.filter_map @~ List.of_seq @@ Forest_scanner.scan_directories dirs in
  let@ _, basename = Option.bind (EP.split fp) in
  let addr = Filename.chop_extension basename in
  let native = EP.native_exn fp in
  let source_path = if dev then Some (Unix.realpath native) else None in
  try
    match Parse.parse_file native with
    | Ok code -> Some Code.{ source_path; addr = Some addr; code }
    | Error diagnostic ->
      if ignore_malformed then None
      else
        begin
          (* This assumes we are running the function inside the tty reporter. *)
          Reporter.Tty.display diagnostic;
          exit 1
        end
  with
    | exn ->
      if ignore_malformed then None
      else
        begin
          Reporter.Tty.display @@
            Asai.Diagnostic.(
              of_text
                Error
                Reporter.Message.Parse_error @@
                textf "%a" Eio.Exn.pp exn
            );
          exit 1
        end

let export_publication ~env (publication : Job.publication) : unit =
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

let plant_assets ~env ~host ~asset_dirs =
  let@ () = Reporter.profile "Read assets" in
  let@ source_path = Seq.iter @~ Dir_scanner.scan_directories asset_dirs in
  let source_path = String.concat "/" source_path in
  let cwd = Eio.Stdenv.cwd env in
  let content = EP.load EP.(cwd / source_path) in
  let iri = Forester_compiler.Asset_router.install ~host ~source_path ~content in
  F.plant_resource @@ T.Asset { iri; host; content }

let render_tree ~env ~host ~tree_dirs ~asset_dirs ~addr ~format : unit =
  let@ () = Reporter.silence in
  let tree_dirs = Eio_util.paths_of_dirs ~env tree_dirs in
  let asset_dirs = Eio_util.paths_of_dirs ~env asset_dirs in
  plant_assets ~env ~host ~asset_dirs;
  let resolver = Compiler.resolver_of_tree_dirs ~host tree_dirs in
  let iri = Iri_scheme.user_iri ~host addr in
  match Compiler.resolve_tree resolver iri with
  | None ->
    let d =
      Asai.Diagnostic.makef
        Error
        (Reporter.Message.Tree_not_found iri)
        "Could not find tree %s."
        addr
    in
    Reporter.Tty.display d
  | Some tree ->
    let analysis =
      Compiler.analyse
        ~host
        ~follow: (`Deep iri)
        resolver
    in
    match analysis with
    | Either.Left graph ->
      Format.printf "%i\n" (Import_graph.nb_vertex graph)
    | Either.Right forest ->
      let expanded = Compiler.expand ~host forest in
      let evaluated = Compiler.eval_all ~host expanded in
      (* Compiler.plant_articles evaluated; *)
      match Option.map Lsp.Uri.of_path tree.source_path with
      | None -> ()
      | Some uri ->
        match Compiler.get uri evaluated with
        | None -> Format.printf "could not find %a" pp_iri iri
        | Some { articles; _ } ->
          let module P = struct let host = host let home = None end in
          let module FF = (val Compiler.to_legacy_forest evaluated) in
          let article =
            List.find
              (
                fun T.{ frontmatter = { iri = iri'; _; }; _; } -> iri' = Some iri
              )
              articles
          in
          match format with
          | XML ->
            let module X = Legacy_xml_client.Make(P)(FF)() in
            let xml = X.render_article article in
            Format.printf
              "%a"
              (Pure_html.pp_xml ~header: false)
              xml
          | JSON
          | HTML ->
            let module H = Htmx_client.Make(struct
              let host = host
              let home = None
            end)(FF)() in
            let html =
              try
                H.render_article article
              with
                | _exn ->
                  Eio.traceln "%a\n" Eio.Exn.pp _exn;
                  Pure_html.HTML.html [] []
            in
            Format.printf "%a\n" Pure_html.pp html

let plant_raw_forest_from_dirs ~env ~host ~tree_dirs ~asset_dirs ~foreign_paths : unit =
  begin
    let@ path = List.iter @~ foreign_paths in
    let path_str = EP.native_exn path in
    let@ () = Reporter.profile @@ Format.sprintf "Implant foreign forest from `%s'" path_str in
    let blob = try EP.load path with _ -> Reporter.fatalf IO_error "Could not read foreign forest blob at `%s`" path_str in
    match Repr.of_json_string (T.forest_t T.content_t) blob with
    | Ok forest ->
      List.iter F.plant_resource forest
    | Error (`Msg err) ->
      Reporter.fatalf Parse_error "Could not parse foreign forest blob: %s" err
    | exception (Iri.Error err) ->
      Reporter.fatalf Parse_error "Encountered error while decoding foreign forest blob: %s" (Iri.string_of_error err)
    | exception exn ->
      Reporter.fatalf Parse_error "Encountered unknown error while decoding foreign forest blob: %s" (Printexc.to_string exn)
  end;
  plant_assets ~env ~host ~asset_dirs;
  begin
    let@ () = Reporter.profile "Expand, evaluate, and analyse forest" in
    let@ result, diagnostics
      =
      List.iter @~
        (
          tree_dirs
          |> Compiler.load
          |> Compiler.parse ~host
          |> Compiler.expand ~host
          |> Compiler.eval_all ~host
          |> Compiler.get_results
          |> Hashtbl.to_seq_values
          |> List.of_seq
        )
    in
    let@ { articles; jobs } = Option.iter @~ result in
    begin
      let@ job = List.iter @~ jobs in
      match Range.(job.value) with
      | Job.LaTeX_to_svg { hash; source; content } ->
        let svg = Build_latex.latex_to_svg ~env ?loc: job.loc source in
        let frontmatter = T.default_frontmatter ~iri: (Iri_scheme.hash_iri ~host hash) () in
        let mainmatter = content ~svg in
        let backmatter = T.Content [] in
        let article = T.{ frontmatter; mainmatter; backmatter } in
        F.plant_resource @@ T.Article article
      | Job.Publish publication ->
        export_publication ~env publication
    end;
    begin
      let@ article = List.iter @~ articles in
      F.plant_resource @@ T.Article article
    end;
    begin
      let non_fatal =
        List.filter_map
          (
            fun
                (Asai.Diagnostic.{ severity; _; } as d)
              ->
              match severity with
              | Error -> Reporter.Tty.display d; exit 1
              | _ -> Some d
          )
          diagnostics
      in
      List.iter Reporter.Tty.display non_fatal
    end
  end

let json_manifest ~host ~home ~dev : string =
  let all_articles = FU.get_all_articles () in
  let module P = struct let host = host let home = home end in
  let module Client = Legacy_xml_client.Make(P)(F)() in
  let module R = Json_manifest_client.Make(Client)(F) in
  Yojson.Basic.to_string @@ R.render_trees ~dev ~host all_articles

let render_forest ~env ~dev ~host ~home : unit =
  let module P = struct let host = host let home = home end in
  let module Client = Legacy_xml_client.Make(P)(F)() in
  let module R = Json_manifest_client.Make(Client)(F) in
  let@ () = Reporter.profile "Render forest" in
  let cwd = Eio.Stdenv.cwd env in
  let all_resources = List.of_seq @@ F.get_all_resources () in
  begin
    let all_articles = List.filter_map (function T.Article article -> Some article | _ -> None) all_resources in
    let json_string = Yojson.Basic.to_string @@ R.render_trees ~dev ~host all_articles in
    let json_path = EP.(cwd / output_dir_name / "forest.json") in
    Eio_util.ensure_context_of_path ~perm: 0o755 json_path;
    EP.save ~create: (`Or_truncate 0o644) json_path json_string
  end;
  begin
    let@ resource = Eio.Fiber.List.iter ~max_fibers: 20 @~ all_resources in
    let@ () = Reporter.easy_run in
    match resource with
    | T.Article article ->
      let@ route = Option.iter @~ Option.map Client.route article.frontmatter.iri in
      let path = EP.(cwd / output_dir_name / route) in
      Eio_util.ensure_context_of_path ~perm: 0o755 path;
      let@ flow = EP.with_open_out ~create: (`Or_truncate 0o644) path in
      let@ writer = Eio.Buf_write.with_flow flow in
      Client.pp_xml ~stylesheet: "default.xsl" (Eio.Buf_write.make_formatter writer) article
    | T.Asset asset ->
      let route = Client.route asset.iri in
      let dest = EP.(cwd / output_dir_name / route) in
      if Eio_util.file_exists dest then ()
      else
        begin
          Eio_util.ensure_context_of_path ~perm: 0o755 dest;
          EP.save ~create: (`Or_truncate 0o644) dest asset.content
        end
  end

let _export ~env ~host : unit =
  let@ () = Reporter.profile "Export forest" in
  let local_resources =
    let@ resource = Seq.filter @~ F.get_all_resources () in
    match resource with
    | T.Article { frontmatter = { iri = Some iri; _ }; _ } ->
      Iri.host iri = Some host
    | T.Asset asset -> asset.host = host
    | _ -> false
  in
  let cwd = Eio.Stdenv.cwd env in
  let result = Repr.to_json_string ~minify: true (T.forest_t T.content_t) @@ List.of_seq local_resources in
  let dir = Eio.Path.(cwd / "export") in
  let filename = host ^ ".json" in
  Eio.Path.mkdirs ~exists_ok: true ~perm: 0o755 dir;
  Eio.Path.save ~create: (`Or_truncate 0o644) Eio.Path.(dir / filename) result
