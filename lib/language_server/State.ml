(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *)

open Forester_frontend
open Forester_compiler

type server = {
  env: Eio_unix.Stdenv.base;
  config: Forester_forest.Config.Forest_config.t;
  lsp_io: LspEio.io;
  should_shutdown: bool;
  documents: Lsp.Text_document.t Compiler.forest;
  parsed: Code.tree Compiler.forest;
  expanded: Syn.t Compiler.forest;
  graphs: (module Forester_forest.Forest_graphs.S);
  (* forest: (module Forester_forest.Forest.S); *)
}

module M = Algaeff.State.Make(struct type t = server end)
include M
