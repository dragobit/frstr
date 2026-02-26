(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_prelude
open Forester_core
open Forester_compiler
open Forester_frontend

open struct
  module T = Types
  module EP = Eio.Path
  module Env = Html_client.Env
  module H = Pure_html.HTML
end

let respond_html ~status ~body =
  let body = Pure_html.to_string body in
  let headers = Http.Header.of_list [("Content-Type", "text/html")] in
  Cohttp_eio.Server.respond_string ~headers ~status ~body

let theme_dir ~env =
  let theme_site : string list = Theme_site.Sites.themes in
  assert (List.length theme_site = 1);
  let base_dir = List.hd theme_site in
  EP.(env#fs / base_dir / "default")

let mimetype : Router.static -> string =
 fun route ->
  match route with
  | Favicon -> "image/x-icon"
  | Stylesheet -> "text/css"
  | Search_menu -> "text/html"
  | Htmx -> "application/javascript"
  | Js_bundle -> "application/javascript"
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
    | Search_menu -> Search_menu.v
    | Htmx -> load_file "htmx.js"
    | Stylesheet -> load_file "style.css"
  in
  Cohttp_eio.Server.respond_string ~headers ~status:`OK ~body ()

let tree_handler ~(forest : State.t) ~headers uri =
  let href = URI_scheme.named_uri ~base:forest.config.url uri in
  let htmx = Option.is_some @@ Http.Header.get headers "Hx-Request" in
  let env = Env.{(default ~forest) with htmx} in
  let render =
    if htmx then Htmx_client.render_content ~env
    else Html_client.render_content ~env
  in
  let content =
    match Headers.parse_content_target headers with
    | Some target ->
      Option.map
        (Fun.compose H.null render)
        (State.get_content_of_transclusion ~forest {target; href})
    | None ->
      Option.map
        (Html_client.render_article ~env)
        (State.get_article ~forest href)
  in
  let status = match content with None -> `Not_found | Some _ -> `OK in
  match content with
  | None -> Cohttp_eio.Server.respond_string ~status ~body:"" ()
  | Some body -> respond_html ~status ~body ()

let query_handler ~forest ~resource =
  let query_parser =
    Repr.of_json_string
      Datalog_expr.(query_t Repr.string (T.vertex_t T.content_t))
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
  | None ->
    Cohttp_eio.Server.respond_string ~status:`Bad_request ~body:"bad query" ()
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
    match run_query ~forest query with
    | None ->
      Cohttp_eio.Server.respond_string ~status:`Internal_server_error
        ~body:
          "Internal error: Running query returned something unexpected. This \
           is a bug. Something is wrong with Driver.update"
        ()
    | Some vs when Vertex_set.cardinal vs = 0 ->
      Cohttp_eio.Server.respond_string ~headers:delete_section_headers
        ~status:`OK ~body:"" ()
    | Some vertex_set ->
      let body = Htmx_client.render_query_result ~forest vertex_set in
      respond_html ~status:`OK ~body ()
  end

let search_handler ~(request : Http.Request.t) ~forest ~body =
  if request.meth = `POST then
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
    let env = Env.default ~forest in
    Search_menu.results ~env (List.map snd search_results)
  else ""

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
  | NoMatch -> Cohttp_eio.Server.respond_string ~status:`Not_found ~body:"" ()
  | Routes.FullMatch route | Routes.MatchWithTrailingSlash route -> begin
    match route with
    | Static route -> static_handler ~env route
    | _ -> begin
      match !forest with
      | None ->
        let body = Pure_html.to_string Pages.config_picker in
        Cohttp_eio.Server.respond_string ~body ~status:`OK ()
      | Some forest -> begin
        match route with
        | Static _ -> assert false
        | Index ->
          let headers = Http.Header.of_list [("Content-Type", "text/html")] in
          let body = Pure_html.to_string (Pages.index ()) in
          Cohttp_eio.Server.respond_string ~headers ~status:`OK ~body ()
        | Tree uri -> tree_handler ~forest ~headers:request_headers uri
        | Home ->
          tree_handler ~forest ~headers:request_headers
            (URI.path_string forest.config.home)
        | Search ->
          let status =
            if not (request.meth = `POST) then `OK else `Method_not_allowed
          in
          let body = search_handler ~request ~forest ~body:request_body in
          Cohttp_eio.Server.respond_string ~body ~status ()
        | Query -> query_handler ~forest ~resource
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
    | Some config -> (
      match Config_parser.parse_forest_config_file config with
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
    Cohttp_eio.Server.run socket server ~on_error:log_warning
  end
  else
    Eio.Fiber.both
      (fun () -> Cohttp_eio.Server.run socket server ~on_error:log_warning)
      (fun () ->
        try start_browser ~env local_url
        with _exn ->
          Logs.app (fun m ->
              m "To view your forest, open %s in your browser." local_url))
