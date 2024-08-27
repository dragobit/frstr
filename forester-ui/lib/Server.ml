open Forester_core
(* TODO: This code assumes that all trees in the cache are up to date,
   meaning that we still need to think about how to update after an API call
   modifies the forest.
*)

type route =
  | New of (string, addr) Either.t
  | Build
  | Tree of addr
  | Query
  | Config

let new_with_prefix () =
  Routes.(
    (s "foo" / s "prefix" / str /? nil) @-->
      fun (a : string) -> New (Left a)
  )

let new_addr () =
  Routes.(
    (s "foo" / str /? nil) @-->
      fun (id : string) -> New (Right (Addr.user_addr id))
  )

let build () =
  Routes.(
    (s "build" /? nil) @--> Build
  )

let query () =
  Routes.(
    (s "query" /? nil) @--> Query
  )

let config () =
  Routes.(
    (s "config" /? nil) @--> Config
  )

let tree () =
  Routes.(
    (s "trees" / str /? nil) @-->
      fun (str : string) -> Tree (Addr.user_addr str)
  )

let router =
  Routes.one_of
    [
      new_addr ();
      new_with_prefix ();
      build ();
      query ();
      tree ();
      config ();
    ]

let respond_with_json json =
  (
    Http.Response.make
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

let respond_with_tree tree =
  let json =
    (* TODO: figure out how to use json encoders and decoders with Eio. That
       will probably be more efficient than going thru strings everytime
    *)
    Repr.to_json_string ~minify: true Xml_tree.(article_t content_t) tree
  in
  respond_with_json json

module Make (F: Common.Params) = struct
  let make_response = Http.Response.make
  let server_error = make_response ~status: `Internal_server_error ()
  let body_of_string = Cohttp_eio.Body.of_string

  let api method_ route body =
    match method_, route with
    | `POST, Query ->
      begin
        let res =
          Eio.Flow.read_all body
          |> Repr.of_json_string (Query.expr_t Query.dbix_t)
        in
        match res with
        | Ok expr ->
          F.run_query expr
          |> Addr_set.to_list
          |> Repr.to_json_string (Repr.list Addr.t)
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
        body_of_string json
      )
    | `GET, (Tree addr) ->
      begin
        let tree = Cache.get_output_opt addr F.cache in
        match tree with
        | Some tree -> respond_with_tree tree
        | None -> (make_response ~status: `Not_found (), body_of_string "")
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

  let handler = fun _socket request body ->
    let path = Http.Request.resource request in
    let route = Routes.match' router ~target: path in
    let method_ = Http.Request.(request.meth) in
    match route with
    | Routes.FullMatch r
    | Routes.MatchWithTrailingSlash r ->
      api method_ r body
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
        and server = Cohttp_eio.Server.make ~callback: handler ()
        in
        Cohttp_eio.Server.run socket server ~on_error: log_warning
end
