module Compiler = Forester_compiler
open Forester_core
open Addr

(* TODO: think about how we want to route. This router just checks if the path
   consists of a single segment and makes a user_addr of that string.
   Eventually we want:

   - encode/decode query expressions so that the elm frontend can make queries.
     In the uri library, queries are represented as `(string * string list) list`
     This type is not recursive, so it seems we need to figure out a way to
     serialize a query expression into a list of strings...
*)

type route = Addr of addr | Query of Query.dbix Query.addr_expr Query.expr

let of_query_expr : _ Query.expr -> (string * string list) list = function
  | Query.Rel (_, _, _, _) -> [ ("rel", []) ]
  | Query.Isect _ -> [ ("isect", []) ]
  | Query.Union _ -> [ ("union", []) ]
  | Query.Complement _ -> [ ("complement", []) ]
  | Query.Union_fam (_, _) -> [ ("union_fam", []) ]
  | Query.Isect_fam (_, _) -> [ ("isect_fam", []) ]

let to_query_expr : (string * string list) list -> (_ Query.expr, unit) Result.t
    = function
  | _ -> Error ()

let route : Uri.t -> (route, unit) Result.t =
 fun uri ->
  let path = Uri.path uri in
  let _query = Uri.query uri |> to_query_expr in
  let segments =
    String.split_on_char '/' path |> List.filter (fun s -> s <> String.empty)
  in
  match segments with
  | [] -> Error ()
  | [ x ] -> (
      match x with
      | "config" -> Ok (Addr (User_addr "config"))
      | _ -> Ok (Addr (User_addr x)))
  | _ -> Error ()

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
  let handler _socket request _body =
    let addr = Http.Request.resource request |> Uri.of_string |> route in
    match request.meth with
    | `GET -> (
        match addr with
        | Ok (Addr addr) -> (
            let tree = Cache.get_output_opt addr F.cache in
            match tree with
            | Some tree -> respond_with_tree tree
            | None ->
                ( Http.Response.make ~status:`Not_found (),
                  Cohttp_eio.Body.of_string "" ))
        | Ok (Query _) ->
            ( Http.Response.make ~status:`Internal_server_error (),
              Cohttp_eio.Body.of_string "Don't know how to handle this route" )
        | Error _ ->
            ( Http.Response.make ~status:`Internal_server_error (),
              Cohttp_eio.Body.of_string "Don't know how to handle this route" ))
    | `Other _ | `OPTIONS | `PUT | `CONNECT | `TRACE | `DELETE | `HEAD | `POST
    | `PATCH ->
        ( Http.Response.make ~status:`Internal_server_error (),
          Cohttp_eio.Body.of_string "Don't know how to handle this request" )

  let log_warning ex = Logs.warn (fun f -> f "%a" Eio.Exn.pp ex)

  let run ~env ~port =
    Eio.Switch.run @@ fun sw ->
    let socket =
      Eio.Net.listen env#net ~sw ~backlog:128 ~reuse_addr:true
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
    and server = Cohttp_eio.Server.make ~callback:handler () in
    Cohttp_eio.Server.run socket server ~on_error:log_warning
end
