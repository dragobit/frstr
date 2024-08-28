open Forester_prelude
open Forester_core
open Forester_frontend
open Forester_forest
open Forester_ui
module Tty = Asai.Tty.Make(Reporter.Message)

let easy_run k =
  let fatal diagnostics = Tty.display diagnostics (* exit 1 *) in
  Reporter.run ~emit: (Fun.const ()) ~fatal k

let () =
  Printexc.record_backtrace true;
  let@ () = easy_run in
  let@ env = Eio_main.run in
  Eio.Switch.run @@
    fun sw ->
      let module G = Forest_graphs.Make () in
      let module F : Params = struct
        include Forest.Make(G)

        let cache = Cache.setup ~env
        let config = Config.parse_forest_config_file "forest.toml"
      end in
      let module Server = Server.Make(F) in
      let module Repl = Repl.Make(F) in
      let paths = paths_of_dirs ~env F.config.trees in
      let _ = Cache.update_outputs paths F.cache ~env in
      let () = Eio.Fiber.fork ~sw @@ fun () -> Server.run ~env ~port: 8000 in

      (* Server.run ~env ~port: 8000 *)
      Repl.run ~env
