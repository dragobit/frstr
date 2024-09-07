open Forester_prelude
open Forester_core
open Forester_frontend
open Forester_forest
open Forester_ui
module Tty = Asai.Tty.Make(Reporter.Message)
include Cache

let easy_run k =
  let fatal diagnostics = Tty.display diagnostics in
  Reporter.run ~emit: (Fun.const ()) ~fatal k

let () =
  Printexc.record_backtrace true;
  let@ () = easy_run in
  let@ env = Eio_main.run in
  let@ () = Lwt_eio.with_event_loop ~clock: env#clock ~debug: false in
  let@ sw = Eio.Switch.run ?name: None in

  (* TODO: https://github.com/mirage/irmin/issues/2328#issuecomment-2335167752 *)
  (* let@ () = Mirage_crypto_rng_eio.run (module Mirage_crypto_rng.Fortuna) env in *)
  let module G = Forest_graphs.Make () in
  let module F = struct
    module I = struct
      let config = Irmin_git.config "/tmp/test-remote"
    end

    module Store = Forester_frontend.Cache.Make(I)(G)
    include Forest.Make(Store)(G)
    let config = Config.parse_forest_config_file "forest.toml"
  end in
  let module Server = Server.Make(F) in
  let module Repl = Repl.Make(F)(Server) in
  let () = Eio.Fiber.fork ~sw @@ fun () -> Server.run ~env ~port: 8000 in
  Repl.run ~env
