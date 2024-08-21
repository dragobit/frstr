open Forester_core
open Forester_frontend
open Forester_ui
module Tty = Asai.Tty.Make (Reporter.Message)

let easy_run k =
  let fatal diagnostics =
    Tty.display diagnostics;
    exit 1
  in
  Reporter.run ~emit:(Fun.const ()) ~fatal k

let rec repl stdin =
  let str = Eio.Buf_read.line stdin in
  let _ = print_endline str in
  repl stdin

let text = "hello world"

let handler _socket request _body =
  match Http.Request.resource request with
  | "/" -> (Http.Response.make (), Cohttp_eio.Body.of_string text)
  | "/html" ->
      ( Http.Response.make
          ~headers:(Http.Header.of_list [ ("content-type", "text/html") ])
          (),
        (* Use a plain flow to test chunked encoding *)
        Eio.Flow.string_source text )
  | _ -> (Http.Response.make ~status:`Not_found (), Cohttp_eio.Body.of_string "")

let log_warning ex = Logs.warn (fun f -> f "%a" Eio.Exn.pp ex)

let run ~env ~port =
  Eio.Switch.run @@ fun sw ->
  let socket =
    Eio.Net.listen env#net ~sw ~backlog:128 ~reuse_addr:true
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
  and server = Cohttp_eio.Server.make ~callback:handler () in
  Cohttp_eio.Server.run socket server ~on_error:log_warning

let () =
  Printexc.record_backtrace true;
  easy_run @@ fun () -> 
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let () =
    Eio.Fiber.fork ~sw @@ fun () ->
    run ~env ~port:8000
  in 
  Repl.run ~env ~config_file:"forest.toml"
