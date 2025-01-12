(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

module T = Forester_core.Types

type resource = T.content T.resource

type t = {
  env: Eio_unix.Stdenv.base;
  config: Config.Forest_config.t;
  units: Forester_compiler.Expand.Env.t;
  documents: (Lsp.Uri.t, Lsp.Text_document.t) Hashtbl.t;
  parsed: Forester_compiler.Code.tree Forest.t;
  expanded: Forester_compiler.Syn.t Forest.t;
  diagnostics: Diagnostic_store.t;
  resources: resource Forest.t;
  graphs: (module Forest_graphs.S);
}

val documents : t -> (Diagnostic_store.key, Lsp.Text_document.t) Hashtbl.t
val parsed : t -> Forester_compiler.Code.tree Forest.t
val resources : t -> resource Forest.t
val expanded : t -> Forester_compiler.Syn.t Forest.t
val graphs : t -> (module Forest_graphs.S)
val config : t -> Config.Forest_config.t
val env : t -> Eio_unix.Stdenv.base
val diagnostics : t -> Diagnostic_store.t
val units : t -> Forester_compiler.Expand.Env.t
val with_config : Config.Forest_config.t -> t -> t
