(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_core
open Forester_compiler

open struct
  module L = Lsp.Types
  module Lsp_Diagnostic = Lsp.Types.Diagnostic
  module Broadcast = Lsp.Server_notification
  module RPC = Jsonrpc
end

let send packet =
  let server = Lsp_state.get () in
  LspEio.send server.lsp_io packet

let render_lsp_related_info (uri : L.DocumentUri.t) (label : Diagnostic.Label.t)
    : L.DiagnosticRelatedInformation.t =
  let range = Lsp_shims.lsp_range_of_range label.range in
  let location = L.Location.create ~uri ~range in
  let message = Format.asprintf "%a" Diagnostic.Message.pp label.message in
  L.DiagnosticRelatedInformation.create ~location ~message

let render_lsp_diagnostic (uri : L.DocumentUri.t) (diag : 'a Diagnostic.t) :
    Lsp_Diagnostic.t =
  let range = Lsp_shims.lsp_range_of_range @@ (List.hd diag.labels).range in
  let severity =
    Lsp_shims.Diagnostic.lsp_severity_of_severity @@ diag.severity
  in
  let code =
    `String "todo"
    (*diag.code*)
  in
  let source =
    let Lsp_state.{forest; _} = Lsp_state.get () in
    let uri = URI_scheme.lsp_uri_to_uri ~base:forest.config.url uri in
    let@ doc =
      Option.map @~ Option.bind (State.find_opt forest uri) Tree.to_doc
    in
    Lsp.Text_document.text doc
  in
  let message = Format.asprintf "%a" Diagnostic.Message.pp diag.message in
  let relatedInformation = List.map (render_lsp_related_info uri) diag.labels in
  Lsp_Diagnostic.create ~range ~severity ~code ?source
    ~message:(`String message) ~relatedInformation ()

let broadcast notif =
  let msg = Broadcast.to_jsonrpc notif in
  send @@ RPC.Packet.Notification msg

let publish (uri : Lsp.Uri.t) (diagnostics : 'a Diagnostic.t list) =
  let diagnostics = List.map (render_lsp_diagnostic uri) diagnostics in
  let params = L.PublishDiagnosticsParams.create ~uri ~diagnostics () in
  broadcast @@ PublishDiagnostics params
