(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_frontend
module L = Lsp.Types

let compute
    (params : L.DidChangeTextDocumentParams.t)
  =
  let server = State.get () in
  let host = server.config.host in
  match params with
  | { textDocument = { uri; _ }; contentChanges } ->
    match Compiler.resolve ~host uri server.documents with
    | None -> assert false
    | Some doc ->
      let iri = Util.uri_to_iri ~host uri in
      let new_doc = Lsp.Text_document.apply_content_changes doc contentChanges in
      Compiler.plant iri new_doc server.documents;
      Diagnostics.compute ~host new_doc
