open Forester_core
open Forester_frontend
open Forester_forest
open Forester_ui
module Tty = Asai.Tty.Make (Reporter.Message)

let easy_run k =
  let fatal diagnostics =
    Tty.display diagnostics;
    exit 1
  in
  Reporter.run ~emit:(Fun.const ()) ~fatal k

let setup_cache ~env =
  let cache_path = Eio.Path.(env#cwd / "build") in
  let clock = Eio.Stdenv.clock env in
  let cache_config = Irmin_fs_unix.conf ~path:cache_path ~clock in
  let repo = Irmin_defs.Store.Backend.Repo.v cache_config in
  Irmin_defs.Store.main repo

let rec repl stdin =
  let str = Eio.Buf_read.line stdin in
  let _ = print_endline str in
  repl stdin

let () =
  Printexc.record_backtrace true;
  easy_run @@ fun () ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let module G = Forest_graphs.Make () in
  let module F = struct
    include Forest.Make (G)

    let cache = setup_cache ~env
  end in
  let module Server = Server.Make (F) in
  let module Repl = Repl.Make (F) in
  let () = Eio.Fiber.fork ~sw @@ fun () -> Server.run ~env ~port:8000 in
  let config = Config.parse_forest_config_file "forest.toml" in
  Repl.run ~env ~config
