open Forester_prelude
open Forester_core
open Forester_forest
open Forester_frontend

module X = Xml_tree
(* TODO: This code assumes that all trees in the cache are up to date,
   meaning that we still need to think about how to update after an API call
   modifies the forest.
*)

(* Once we start handling user assets, we need a way to serve a static directory.
   For now, I am manually adding routes for fonts etc.
   *)

type api =
  | New of (string, Addr.t) Either.t
  | Index
  | Build
  | Article of iri
  | Query
  | Config
  | Stylesheet

module Content_type = struct
  type t = Json | Html | Forester
  let of_string = fun str ->
      match str with
      | "text/html" -> Ok (Html)
      | "application/json" -> Ok (Json)
      | "application/forester" -> Ok (Forester)
      | _ -> Error "unknown content type"

  let get (header : Http.Header.t) =
    match Http.Header.get header "Content-Type" with
    | Some str -> of_string str
    | None -> Error "no Content-Type header set"
end

let make_response = Http.Response.make
let server_error = make_response ~status: `Internal_server_error ()
let body_of_string = Cohttp_eio.Body.of_string

let respond_with_json json =
  (
    make_response
      ~headers: (
        Http.Header.of_list
          [
            ("content-type", "application/json");
            ("Access-Control-Allow-Origin", "*"); (* HACK: remove this*)
          ]
      )
      (),
    Cohttp_eio.Body.of_string json
  )

module type S = sig
  val run : env: Forester.env -> port: int -> 'a

  val docs : X.content X.article
end

module Make
  (F: sig
    include Forest.S
    val config : Forester_frontend.Config.Forest_config.t
  end) :
  S
= struct
  (* NOTE: https://fetch.spec.whatwg.org/ *)

  let new_with_prefix = Routes.((s "new" / s "prefix" / str /? nil))
  let new_addr = Routes.((s "new" / str /? nil))
  let build = Routes.((s "build" /? nil))
  let query = Routes.((s "query" /? nil))
  let config = Routes.((s "config" /? nil))
  let article = Routes.((s "trees" / str /? nil))
  let style = Routes.((s "style.css" /? nil))

  let routes =
    let open Routes in
    [
      route Routes.nil Index;
      route new_addr (fun str -> New (Right (Some (Addr.user_addr ~host: None str))));
      route new_with_prefix (fun str -> New (Left str));
      route build Build;
      route query Query;
      (* TODO: remotes*)
      route article (fun str -> Article (Addr.user_addr ~host: None str));
      route config Config;
      route style Stylesheet;
    ]

  let router = Routes.one_of routes

  let docs =
    let open DSL in
    let route_docs =
      routes
      |> List.map
        (
          fun route ->
            let doc : api -> _ X.content_node = function
              | New (Right _addr) ->
                text
                  (
                    Format.asprintf
                      {| Create a new tree with address %a. |}
                      Addr.pp
                      _addr
                  )
              | New (Left pfx) ->
                text
                  (Format.asprintf "Create the next tree with prefix %s" pfx)
              | Build ->
                text
                  "Build the forest. TODO: Implement. look at silviculture for reference"
              | Article _ ->
                text
                  "Get the tree at address :str"
              | Query ->
                text
                  "Post a JSON-encoded query, get the list of addresses that match"
              | Config ->
                text
                  "Get the config of the forester server"
              | _ ->
                text
                  ""
            in
            let target = Format.asprintf "%a" Routes.pp_route route in
            match Routes.match' ~target router with
            | Routes.FullMatch r -> li [doc r]
            | Routes.MatchWithTrailingSlash r -> li [doc r]
            | Routes.NoMatch -> text "Could not match"
        )
      |> ul
    in
    X.{
      frontmatter = empty_frontmatter;
      mainmatter = content @@ [p [route_docs]];
      backmatter = Content []
    }

  module Html_client = Html_client.Make(struct let root = Some "index" end)(F)()

  (*  WARNING: very ad-hoc *)
  let api ~env method_ route body =
    match method_, route with
    | `POST, Query ->
      begin
        let res =
          Eio.Flow.read_all body
          |> Repr.of_json_string (Query.expr_t (Xml_tree.(vertex_t content_t)) Query.dbix_t)
        in
        match res with
        | Ok expr ->
          F.run_query expr
          |> Vertex_set.to_list
          |> Repr.to_json_string (Repr.list Xml_tree.(vertex_t content_t))
          |> respond_with_json
        | Error _ -> respond_with_json "{}"
      end
    | `GET, Config ->
      let json =
        Repr.to_json_string
          ~minify: true
          Config.Forest_config.t
          F.config
      in
      respond_with_json json
    | `GET, Stylesheet ->
      let contents = Eio.Path.(load (env#cwd / "assets/style.css")) in
      Cohttp_eio.Server.respond ~status: `OK ~body: (Eio.Flow.string_source contents) ()
    | `GET, Index ->
      let open Pure_html in
      let open HTML in
      let tree =
        match F.get_article (Iri.of_string "aw-0001") with
        | Some article -> div [] [txt "hello"; Html_client.render_article article]
        | None -> div [] [txt "not found"]
      in
      let page =
        html
          [lang "en"]
          [
            head
              []
              [
                meta [charset "UTF-8"];
                meta [name "viewport"; content "width=device-width, initial-scale=1.0"];
                title [] "Dream-html";
                script [src "https://unpkg.com/htmx.org@2.0.2"] "";
                link [rel "stylesheet"; href "style.css"]
              ];
            body
              []
              [tree]
          ]
        |> to_string
      in
      Cohttp_eio.Server.respond ~status: `OK ~body: (Eio.Flow.string_source @@ page) ()
    | `GET, (Article iri) ->
      begin
        match F.get_article iri with
        | Some t ->
          let json = Repr.to_json_string ~minify: true Xml_tree.(article_t content_t) t in
          respond_with_json json
        | None ->
          (make_response ~status: `Not_found (), body_of_string "")
      end
    | `POST, (New s) ->
      begin
        match s with
        | Right _ ->
          (server_error, body_of_string "Don't know how to handle this API call")
        | Left prefix ->
          let res =
            Forester.create_tree
              ~env
              ~dest: (Eio.Path.(Eio.Stdenv.fs env / (List.nth F.config.trees 1)))
              ~prefix
              ~template: None
              ~mode: `Sequential
          in
          make_response ~status: `Created (), body_of_string res
      end
    | `OPTIONS, _ ->
      Http.Response.make
        ~headers: (
          Http.Header.of_list
            [
              ("Allow", "OPTIONS, GET, HEAD, POST");
              ("Access-Control-Allow-Origin", "*");
              ("Access-Control-Allow-Headers", "Content-type");
            ]
        )
        (),
      Cohttp_eio.Body.of_string ""
    | _, _ -> (server_error, body_of_string "Don't know how to handle this API call")

  let handler = fun ~env _socket request body ->
      let path = Http.Request.resource request in
      let matched_route = Routes.match' router ~target: path in
      let methd = Http.Request.(request.meth) in
      match matched_route with
      | Routes.FullMatch r
      | Routes.MatchWithTrailingSlash r ->
        api ~env methd r body
      | Routes.NoMatch -> (server_error, body_of_string "")

  let log_warning ex = Logs.warn (fun f -> f "%a" Eio.Exn.pp ex)

  let run ~env ~port =
    let@ sw = Eio.Switch.run ?name: None in
    let socket =
      Eio.Net.listen
        env#net
        ~sw
        ~backlog: 128
        ~reuse_addr: true
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
    and server = Cohttp_eio.Server.make ~callback: (handler ~env) ()
    in
    Cohttp_eio.Server.run socket server ~on_error: log_warning
end
