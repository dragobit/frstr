(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

module State = Analysis.State
module L = Lsp.Types

let compute
    ({ textDocument = { uri; _ } } as params: L.DidOpenTextDocumentParams.t)
  =
  let server = State.get () in
  let host = server.config.host in
  let document =
    Lsp.Text_document.make
      ~position_encoding: `UTF16
      params
  in
  Analysis.plant uri document server.documents;
  Diagnostics.compute ~host document

(* let reparsed = Analysis.reparse ~host document server.parsed in *)
(* let parsing_diagnostics = Analysis.get_diagnostics uri server.parsed in *)
(* let expn = Analysis.expand ~uri ~host server.parsed in *)
(* let expn_diagnostics = Analysis.get_diagnostics uri expn in *)
(* let eval_diagnostics, _result = Analysis.eval ~host: server.config.host uri expn in *)
(* State.set { server with parsed = reparsed; expanded = expn }; *)
(* Publish.publish uri (parsing_diagnostics @ expn_diagnostics @ eval_diagnostics) *)
