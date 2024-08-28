(* Junk that will disappear once this code (or its clean reimplementation) has
   been merged into main *)
open Forester_forest

let path_of_dir ~env dir =
  Eio.Path.(Eio.Stdenv.fs env / dir)

let paths_of_dirs ~env =
  List.map (path_of_dir ~env)

(* type env = Eio_unix.Stdenv.base *)

module type Params = sig
  include Forest.S

  val config : Forester_frontend.Config.Forest_config.t
  val cache : Irmin_defs.Store.t
end
