module Compiler = Forester_compiler
open Forester_core
open Addr

(* TODO: think about how we want to route. This router just checks if the path
   consists of a single segment and makes a user_addr of that string*)

let route : Uri.t -> (addr, unit) Result.t =
 fun uri ->
  let path = Uri.path uri in
  let segments =
    String.split_on_char '/' path |> List.filter (fun s -> s <> String.empty)
  in
  match segments with
  | [] -> Error ()
  | [ x ] -> Ok (User_addr x)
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

let handler cache _socket request _body =
  let addr = Http.Request.resource request |> Uri.of_string |> route in
  match addr with
  | Ok addr -> (
      let tree = Cache.get_output_opt addr cache in
      match tree with
      | Some tree -> respond_with_tree tree
      | None ->
          ( Http.Response.make ~status:`Not_found (),
            Cohttp_eio.Body.of_string "" ))
  | Error _ ->
      ( Http.Response.make ~status:`Internal_server_error (),
        Cohttp_eio.Body.of_string "" )

let log_warning ex = Logs.warn (fun f -> f "%a" Eio.Exn.pp ex)

let run ~env ~port ~cache =
  Eio.Switch.run @@ fun sw ->
  let socket =
    Eio.Net.listen env#net ~sw ~backlog:128 ~reuse_addr:true
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
  and server = Cohttp_eio.Server.make ~callback:(handler cache) () in
  Cohttp_eio.Server.run socket server ~on_error:log_warning
