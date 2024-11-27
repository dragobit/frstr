(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_frontend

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
  let iri = Util.uri_to_iri ~host uri in
  Compiler.plant iri document server.documents;
  Diagnostics.compute ~host document
