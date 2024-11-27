(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_frontend

module L = Lsp.Types

let compute ~host (document : Lsp.Text_document.t) =
  let server = State.get () in
  let env = server.env in
  let uri = Lsp.Text_document.documentUri document in
  let iri = Util.uri_to_iri ~host uri in
  Forester.plant_assets ~env ~host ~asset_dirs: (Eio_util.paths_of_dirs ~env server.config.assets);
  let reparsed = Compiler.reparse ~host document server.parsed in
  let expn = Compiler.expand ~host reparsed in
  let expn_diagnostics = Compiler.get_diagnostics iri expn in
  let eval_diagnostics, _result = Compiler.eval ~host iri expn in
  let parsing_diagnostics = Compiler.get_diagnostics iri reparsed in
  State.set { server with parsed = reparsed; expanded = expn };
  Publish.publish uri (parsing_diagnostics @ expn_diagnostics @ eval_diagnostics)
