(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

module State = Analysis.State
module L = Lsp.Types

let compute
    (params : L.DidChangeTextDocumentParams.t)
  =
  let server = State.get () in
  let host = server.config.host in
  match params with
  | { textDocument = { uri; _ }; contentChanges } ->
    match Analysis.get uri server.documents with
    | None -> assert false
    | Some doc ->
      let new_doc = Lsp.Text_document.apply_content_changes doc contentChanges in
      Analysis.plant uri new_doc server.documents;
      Diagnostics.compute ~host new_doc

(* let reparsed = Analysis.reparse ~host new_doc server.parsed in *)
(* let parsing_diagnostics = Analysis.get_diagnostics uri reparsed in *)
(* let expn = Analysis.expand ~uri ~host server.parsed in *)
(* let expn_diagnostics = Analysis.get_diagnostics uri expn in *)
(* let eval_diagnostics, _result = Analysis.eval ~host: server.config.host uri expn in *)
(* State.set { server with parsed = reparsed; expanded = expn }; *)
(* Publish.publish uri (parsing_diagnostics @ expn_diagnostics @ eval_diagnostics) *)
