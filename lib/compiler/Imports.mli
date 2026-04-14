(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core

type analysis_env = {
  follow: bool;
  forest: State.t;
  graph: Forest_graph.t;
  mutable errors: Error.t list;
}

val load_tree : Eio.Fs.dir_ty Eio.Path.t -> Tree.(loaded tree)
val build : State.t -> Error.t list * Forest_graph.t
val dependencies : uri:URI.t option -> Code.t -> State.t -> Forest_graph.t
val resolve_uri_to_code :
  forest:State.t -> URI.t -> (Tree.(parsed tree), Error.t list) Result.t
val fixup : uri:URI.t -> Tree.(parsed tree) -> State.t -> unit
