(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_frontend

module State = Analysis.State
module L = Lsp.Types

let compute ~host (document : Lsp.Text_document.t) =
  let server = State.get () in
  let env = server.env in
  let uri = Lsp.Text_document.documentUri document in
  Forester.plant_assets ~env ~host ~asset_dirs: (Eio_util.paths_of_dirs ~env server.config.assets);
  let reparsed = Analysis.reparse ~host document server.parsed in
  let expn = Analysis.expand ~uri ~host reparsed in
  let expn_diagnostics = Analysis.get_diagnostics uri expn in
  let eval_diagnostics, _result = Analysis.eval ~host uri expn in
  let parsing_diagnostics = Analysis.get_diagnostics uri reparsed in
  State.set { server with parsed = reparsed; expanded = expn };
  Publish.publish uri (parsing_diagnostics @ expn_diagnostics @ eval_diagnostics)
