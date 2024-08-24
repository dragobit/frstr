open Forester_core

type route = New | Build | Addr of addr | Query | Config

let respond_with_tree tree =
  let json =
    Repr.to_json_string ~minify:true Xml_tree.(article_t content_t) tree
  in
  ( Http.Response.make
      ~headers:
        (Http.Header.of_list
           [
             ("content-type", "application/json");
             ("Access-Control-Allow-Origin", "*");
           ])
      (),
    Cohttp_eio.Body.of_string json )

module Make (F : Common.Params) = struct
  (* TODO: a proper URL parser *)
  let route : Uri.t -> (route, unit) Result.t =
   fun uri ->
    let path = Uri.path uri in
    let segments =
      String.split_on_char '/' path |> List.filter (fun s -> s <> String.empty)
    in
    match segments with
    | [] -> Error ()
    | [ x ] -> (
        match x with
        | "new" -> Ok New
        | "build" -> Ok Build
        | "config" -> Ok Config
        | "query" -> Ok Query
        | _ -> Ok (Addr (User_addr x)))
    | _ -> Error ()

  let make_response = Http.Response.make
  let server_error = make_response ~status:`Internal_server_error ()
  let body_of_string = Cohttp_eio.Body.of_string

  let handler _socket request body =
    let route = Http.Request.resource request |> Uri.of_string |> route in
    match route with
    | Ok r -> (
        match request.meth with
        | `GET -> (
            match r with
            | New ->
                ( server_error,
                  body_of_string "Don't know how to handle this route" )
            | Build ->
                ( server_error,
                  body_of_string "Don't know how to handle this route" )
            | Config ->
                let json =
                  Repr.to_json_string ~minify:true
                    Forester_frontend.Config.Forest_config.t F.config
                in
                ( make_response
                    ~headers:
                      (Http.Header.of_list
                         [
                           ("content-type", "application/json");
                           ("Access-Control-Allow-Origin", "*");
                         ])
                    (),
                  body_of_string json )
            | Addr addr -> (
                let tree = Cache.get_output_opt addr F.cache in
                match tree with
                | Some tree -> respond_with_tree tree
                | None ->
                    (make_response ~status:`Not_found (), body_of_string ""))
            | Query ->
                ( server_error,
                  body_of_string "Don't know how to handle this route" ))
        | `POST -> (
            match r with
            | Query -> (
                let res =
                  Eio.Flow.read_all body
                  |> Repr.of_json_string (Query.expr_t Query.dbix_t)
                in
                match res with
                | Ok expr ->
                    (* TODO: Look up trees in cache. *)
                    let _addrs = F.run_query expr in
                    ( server_error,
                      body_of_string "Don't know how to handle this route" )
                | Error _ ->
                    ( server_error,
                      body_of_string "Don't know how to handle this route" ))
            | _ ->
                ( server_error,
                  body_of_string "Don't know how to handle this route" ))
        | `Other _ | `OPTIONS | `PUT | `CONNECT | `TRACE | `DELETE | `HEAD
        | `PATCH ->
            ( server_error,
              body_of_string "Don't know how to handle this request" ))
    | Error _ ->
        (server_error, body_of_string "Don't know how to handle this route")

  let log_warning ex = Logs.warn (fun f -> f "%a" Eio.Exn.pp ex)

  let run ~env ~port =
    Eio.Switch.run @@ fun sw ->
    let socket =
      Eio.Net.listen env#net ~sw ~backlog:128 ~reuse_addr:true
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
    and server = Cohttp_eio.Server.make ~callback:handler () in
    Cohttp_eio.Server.run socket server ~on_error:log_warning
end
