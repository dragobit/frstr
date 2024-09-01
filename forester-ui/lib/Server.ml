open Forester_core
open Forester_frontend
(* TODO: This code assumes that all trees in the cache are up to date,
   meaning that we still need to think about how to update after an API call
   modifies the forest.
*)

(* Maybe there should be a `command` type that is shared the CLI and the HTTP
   server. Then this module and main.ml just implement a way to command forester via the http server and the command line respectively

   Another thing to consider is if we want to encode the different http methods here.
   If we have n commands and m http methods, there will be n * m combinations
   of those. At the moment I am just ignoring most of these. For example, `New` should be a post request, and `Tree` could be a post, get, delete...
 *)
type route =
  | New of (string, Addr.t) Either.t
  | Build
  | Article of Addr.t
  | Content of Cache.hash
  | Query
  | Config

let new_with_prefix = Routes.((s "new" / s "prefix" / str /? nil))
let new_addr = Routes.((s "new" / str /? nil))
let build = Routes.((s "build" /? nil))
let query = Routes.((s "query" /? nil))
let config = Routes.((s "config" /? nil))
let article = Routes.((s "trees" / str /? nil))
let content = Routes.((s "content" / str /? nil))

let routes =
  let open Routes in
  [
    route new_addr (fun str -> New (Right (Some (Addr.user_addr ~host:None str))));
    route new_with_prefix (fun str -> New (Left str));
    route build Build;
    route query Query;
    route article (fun str -> Article (Some (Addr.user_addr ~host:None str)));
    route content (fun str -> Content (Irmin.Hash.SHA512.unsafe_of_raw_string str));
    route config Config;
  ]

let router = Routes.one_of routes

let documentation : route -> string = function
  | New _ ->
    {|
    Create a new tree. If the call is made to /new/prefix/:str, a tree with prefix str is created. If the call is made to /new/:str, a tree with address str is created.  TODO: handle randomized prefixes
  |}
  | Build -> "Build the forest. TODO: Implement. look at silviculture for reference"
  | Article _ -> "Get the tree at address :str"
  | Content _ -> "Get content of hash"
  | Query -> "Post a JSON-encoded query, get the list of addresses that match"
  | Config -> "Get the config of the forester server"

(* TODO: Print it pretty *)
let render_docs =
  List.map
    (
      fun route ->
        let target = Format.asprintf "%a" Routes.pp_route route in
        let res = Routes.match' ~target router in
        let doc =
          match res with
          | Routes.FullMatch r -> documentation r
          | Routes.MatchWithTrailingSlash r -> documentation r
          | Routes.NoMatch -> ""
        in
        Format.asprintf "%a   %s " Routes.pp_route route doc
    )
    routes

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
            ("Access-Control-Allow-Origin", "*");
          ]
      )
      (),
    Cohttp_eio.Body.of_string json
  )

module Make (F: Common.Params) = struct
  (* NOTE: https://fetch.spec.whatwg.org/ *)

  (* TODO: idiomatic handling of errors. I am returning empty bodies when I
     should be returning error codes, etc. Making calls to non-existent
     endpoints makes the browser complain with CORS errors, which should not
     happen.*)
  let api ~env method_ route body =
    match method_, route with
    | `POST, Query ->
      begin
        let res =
          Eio.Flow.read_all body
          |> Repr.of_json_string (Query.expr_t (Xml_tree.vertex_t Xml_tree.content_t) Query.dbix_t)
        in
        match res with
        | Ok expr ->
          F.run_query expr
          |> Vertex_set.to_list
          (* |> Repr.to_json_string (Repr.list Addr.t) *)
          |> Repr.to_json_string (Repr.list Xml_tree.(vertex_t content_t)) 
          |> respond_with_json
        | Error _ -> respond_with_json "{}"
      end
    | `GET, Config ->
      let json =
        Repr.to_json_string
          ~minify: true
          Forester_frontend.Config.Forest_config.t
          F.config
      in
      respond_with_json json
    | `GET, (Article addr) ->
      begin
        let tree = Cache.get_article addr F.article_store F.content_store in
        match tree with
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
              ~dest: (Common.path_of_dir ~env (List.nth F.config.trees 1))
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
      let route = Routes.match' router ~target: path in
      let method_ = Http.Request.(request.meth) in
      match route with
      | Routes.FullMatch r
      | Routes.MatchWithTrailingSlash r ->
        api ~env method_ r body
      | Routes.NoMatch -> (server_error, body_of_string "")

  let log_warning ex = Logs.warn (fun f -> f "%a" Eio.Exn.pp ex)

  let run ~env ~port =
    Eio.Switch.run @@
      fun sw ->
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
