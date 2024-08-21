module Core = Forester_core
module Compiler = Forester_compiler

let text = "hello"

let handler cache _socket request _body =
  match Http.Request.resource request |> Uri.of_string |> Uri.path with
  | "/" -> (
      let tree = Cache.get_output_opt (User_addr "hello") cache in

      match tree with
      | Some tree ->
          let json =
            Repr.to_json_string ~minify:false
              (Core.Xml_tree.article_t Core.Reps.content_t)
              tree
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
      | None ->
          ( Http.Response.make ~status:`Internal_server_error (),
            Cohttp_eio.Body.of_string "" ))
  | "/html" ->
      ( Http.Response.make
          ~headers:(Http.Header.of_list [ ("content-type", "text/html") ])
          (),
        (* Use a plain flow to test chunked encoding *)
        Eio.Flow.string_source "asfd" )
  | _ -> (Http.Response.make ~status:`Not_found (), Cohttp_eio.Body.of_string "")

let log_warning ex = Logs.warn (fun f -> f "%a" Eio.Exn.pp ex)

let run ~env ~port ~cache =
  Eio.Switch.run @@ fun sw ->
  let socket =
    Eio.Net.listen env#net ~sw ~backlog:128 ~reuse_addr:true
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
  and server = Cohttp_eio.Server.make ~callback:(handler cache) () in
  Cohttp_eio.Server.run socket server ~on_error:log_warning
