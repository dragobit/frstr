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
  mutable errors: error list;
}

val load_tree : Eio.Fs.dir_ty Eio.Path.t -> Lsp.Text_document.t
val build : State.t -> error list * Forest_graph.t
val dependencies : Tree.code -> State.t -> Forest_graph.t
val resolve_uri_to_code :
  State.t -> Forest.key -> (Tree.code, error list) Result.t
val fixup : Tree.code -> State.t -> unit
