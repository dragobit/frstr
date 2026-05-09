(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Forester_compiler
open Forester_frontend
open State.Syntax

open struct
  module T = Types
  module EP = Eio.Path
  module P = Pure_html
  module H = Pure_html.HTML
  module Hx = Pure_html.Hx
  type env = Html_client.env
end

let respond_string = Cohttp_eio.Server.respond_string

let respond_html ~status ~body =
  let body = Pure_html.to_string body in
  let headers = Http.Header.of_list [("Content-Type", "text/html")] in
  respond_string ~headers ~status ~body

let respond_json ~status ~body =
  let body = Yojson.Safe.to_string body in
  let headers = Http.Header.of_list [("Content-Type", "application/json")] in
  respond_string ~headers ~status ~body

let theme_dir ~env =
  let theme_site : string list = Theme_site.Sites.themes in
  assert (List.length theme_site = 1);
  let base_dir = List.hd theme_site in
  EP.(env#fs / base_dir / "default")

let mimetype : Router.static -> string =
 fun route ->
  match route with
  | Favicon -> "image/x-icon"
  | Stylesheet | KaTeX_style -> "text/css"
  | Search_menu -> "text/html"
  | Htmx -> "application/javascript"
  | Js_bundle | KaTeX_bundle -> "application/javascript"
  | Font fontname -> (
    let ext = Filename.extension fontname in
    match ext with
    | ".ttf" -> "font/ttf"
    | ".woff" -> "font/woff"
    | ".woff2" -> "font/woff2"
    | _ -> assert false)

(* Routes that don't depend on a forest*)
let static_handler ~env : Router.static -> Cohttp_eio.Server.response =
 fun route ->
  let load_file f = EP.(load (theme_dir ~env / f)) in
  let mimetype = mimetype route in
  let headers = Http.Header.of_list [("Content-Type", mimetype)] in
  let body =
    match route with
    | Favicon -> load_file "favicon.ico"
    | Font fontname ->
      let font_dir = EP.(native_exn @@ (theme_dir ~env / "fonts")) in
      EP.(load (env#fs / font_dir / fontname))
    | Js_bundle -> load_file "min.js"
    | KaTeX_bundle -> load_file "katex.min.js"
    | KaTeX_style -> load_file "katex.min.css"
    | Search_menu -> Search_menu.v
    | Htmx -> load_file "htmx.js"
    | Stylesheet -> load_file "style.css"
  in
  respond_string ~headers ~status:`OK ~body ()

let tree_handler ~(forest : State.t) ~request_headers uri =
  let href = URI.named_uri ~base:forest.config.url uri in
  let htmx = Option.is_some @@ Http.Header.get request_headers "Hx-Request" in
  let env =
    Html_client.
      {(default_env ~forest) with mode = (if htmx then Dynamic else Static)}
  in
  let render = Html_client.render_content ~env in
  let content =
    match Headers.parse_content_target request_headers with
    | Some target ->
      Option.map (render >>> H.null)
        (State.get_content_of_transclusion ~forest {target; href; range = None})
    | None ->
      Option.map
        (Html_client.render_article ~env)
        (State.get_article ~forest href)
  in
  let status = match content with None -> `Not_found | Some _ -> `OK in
  match content with
  | None -> respond_string ~status ~body:"" ()
  | Some body -> respond_html ~status ~body ()

let query_handler ~(env : env) ~resource =
  let query_parser =
    let open Repr in
    of_json_string @@ Datalog_expr.query_t string T.(vertex_t content_t)
  in
  let query =
    Option.bind (Uri.get_query_param resource "query") (fun query ->
        Result.to_option @@ query_parser @@ Uri.pct_decode @@ query)
  in
  let run_query ~forest q =
    let result, _ = Driver.update (Query q) forest in
    match result with Query_results vertex_set -> Some vertex_set | _ -> None
  in
  match query with
  | None -> respond_string ~status:`Bad_request ~body:"bad query" ()
  | Some query -> begin
    let delete_section_headers =
      (* NOTE: When computing the backmatter, we will sometimes run queries
         return the empty set. In this case, we want to hide the entire
         backmatter section, heading included.*)
      Http.Header.of_list
        [
          ("Hx-Retarget", "closest section.backmatter-section");
          ("Hx-Swap", "delete");
        ]
    in
    match run_query ~forest:env.forest query with
    | None ->
      respond_string ~status:`Internal_server_error
        ~body:
          "Internal error: Running query returned something unexpected. This \
           is a bug. Something is wrong with Driver.update"
        ()
    | Some vs when Vertex_set.cardinal vs = 0 ->
      respond_string ~headers:delete_section_headers ~status:`OK ~body:"" ()
    | Some vertex_set ->
      let to_section =
        T.article_to_section
          ~flags:
            {
              T.default_section_flags with
              expanded = Some false;
              numbered = Some false;
              included_in_toc = Some false;
              metadata_shown = Some true;
            }
      in
      let body =
        H.div []
        @@ List.map
             (to_section >>> Html_client.render_section ~env)
             (Forester.get_sorted_articles ~forest:env.forest vertex_set)
      in
      respond_html ~status:`OK ~body ()
  end

let search_handler ~forest ~body =
  let body = Eio.Flow.read_all body in
  let get_param key =
    Option.map (String.concat "")
    @@ Option.map snd
    @@ List.find_opt (fun (s, _) -> s = key) (Uri.query_of_encoded body)
  in
  let _search_term = Option.value ~default:"" @@ get_param "search" in
  let search_for = get_param "search-for" in
  let search_results =
    match search_for with
    | None -> []
    | Some "title-text" ->
      (* Forester_search.Index.search *)
      (*   forest.search_index *)
      (*   search_term *)
      []
    | Some "full-text" ->
      (* Forester_search.Index.search *)
      (*   forest.search_index *)
      (*   search_term *)
      []
    | Some _ -> assert false
  in
  let env = Html_client.default_env ~forest in
  Search_menu.results ~env (List.map snd search_results)

(* Allows the user to enter a config file name and loads the forest *)
let config_handler ~env request_headers request_body forest =
  let _, form = Form.parse request_headers (Eio.Flow.read_all request_body) in
  match Form.get_field "config_name" form with
  | None ->
    let body = H.div [Hx.target "config-input"] [] in
    respond_html ~body ~status:`Bad_request ()
  | Some filename ->
    let body, status =
      (* This expects an absolute path, we should handle the case when
         the user enters ~/forest/forest.toml *)
      match Config_parser.parse_forest_config_file ~env filename with
      | Error errs ->
        let errors = List.map Error.(config_error >>> render) errs in
        let errors =
          List.map
            (Format.asprintf "%a@."
               Grace_ansi_renderer.(
                 pp_diagnostic ?config:None ?code_to_string:None)
            >>> P.txt "%s")
            errors
        in
        (H.div [] errors, `OK)
      | Ok config ->
        let f = Driver.batch_run ~env ~config ~dev:true in
        forest := Some f;
        let home =
          match f.@{Config.home_uri config} with
          | Some (Article article) -> article
          | _ -> assert false
        in
        ( Html_client.render_article
            ~env:Html_client.{(default_env ~forest:f) with mode = Dynamic}
            home,
          `OK )
    in
    respond_html ~body ~status ()

let handler :
    env:< fs : [> Eio.Fs.dir_ty] Eio.Path.t ; .. > ->
    forest:State.t option ref ->
    Cohttp_eio.Server.conn ->
    Http.Request.t ->
    Cohttp_eio.Body.t ->
    Cohttp_eio.Server.response =
 fun ~env ~forest _socket request request_body ->
  let resource = Uri.of_string request.resource in
  let path = Uri.path resource in
  let request_headers = Http.Request.headers request in
  match Routes.match' ~target:path Router.routes with
  | NoMatch -> respond_string ~status:`Not_found ~body:"" ()
  | Routes.FullMatch route | Routes.MatchWithTrailingSlash route -> begin
    match route with
    | Static route -> static_handler ~env route
    | Config -> config_handler ~env request_headers request_body forest
    | _ -> begin
      match !forest with
      | None -> begin
        match route with
        | Json_manifest -> respond_json ~status:`OK ~body:(`List []) ()
        | _ ->
          let body =
            Templates.(page ~mode:Dynamic ~dev:true [no_config_found])
          in
          respond_html ~body ~status:`OK ()
      end
      | Some forest -> begin
        match route with
        | Static _ | Config -> assert false
        | Index ->
          let body = Templates.index ~mode:Dynamic ~dev:true in
          respond_html ~status:`OK ~body ()
        | Json_manifest -> respond_json ~status:`OK ~body:(`List []) ()
        | Tree uri -> tree_handler ~forest ~request_headers uri
        (* FIXME: *)
        | Foreign_tree uri -> tree_handler ~forest ~request_headers uri
        | Home ->
          tree_handler ~forest ~request_headers
            (URI.path_string forest.config.home)
        | Search ->
          let status =
            if request.meth = `POST then `OK else `Method_not_allowed
          in
          let body = search_handler ~forest ~body:request_body in
          respond_string ~body ~status ()
        | Query ->
          let env = Html_client.dynamic_env ~forest in
          query_handler ~env ~resource
      end
    end
  end

let log_warning ex = Logs.warn (fun f -> f "%a" Eio.Exn.pp ex)

let start_browser ~env url =
  let browser =
    match Sys.os_type with
    | "Unix" -> Sys.getenv "BROWSER"
    | "Win32" | "Cygwin" -> "cmd.exe /c start"
    | _ -> assert false
  in
  let proc_mgr = Eio.Stdenv.process_mgr env in
  Eio.Process.run proc_mgr [browser; url]

let run ~env ~port ~no_browser ~dev ?config () =
  let@ sw = Eio.Switch.run ?name:None in
  let forest =
    match config with
    | None -> ref None
    | Some config_path -> (
      match Config_parser.parse_forest_config_file ~env config_path with
      | Error _ -> ref None
      | Ok config ->
        let forest = Driver.batch_run ~env ~dev ~config in
        ref (Some forest))
  in
  let socket =
    Eio.Net.listen env#net ~sw ~backlog:128 ~reuse_addr:true
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
  and server = Cohttp_eio.Server.make ~callback:(handler ~env ~forest) () in
  let local_url = Format.sprintf "http://localhost:%i" port in
  if no_browser then begin
    Logs.app (fun m -> m "Forester is running on %s" local_url);
    let () = Logs.set_reporter (Logs_fmt.reporter ())
    and () = Logs.Src.set_level Cohttp_eio.src (Some App) in
    Cohttp_eio.Server.run socket server ~on_error:log_warning
  end
  else
    Eio.Fiber.both
      (fun () ->
        let () = Logs.set_reporter (Logs_fmt.reporter ())
        and () = Logs.Src.set_level Cohttp_eio.src (Some Debug) in
        Cohttp_eio.Server.run socket server ~on_error:log_warning)
      (fun () ->
        try start_browser ~env local_url
        with _exn ->
          Logs.app (fun m ->
              m "To view your forest, open %s in your browser." local_url))
