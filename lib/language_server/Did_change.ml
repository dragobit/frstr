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
end

open State.Syntax

let compute (params : L.DidChangeTextDocumentParams.t) =
  let Lsp_state.{forest; _} = Lsp_state.get () in
  let lsp_uri = params.textDocument.uri in
  let uri = URI.of_lsp_uri ~base:forest.config.url lsp_uri in
  let@ tree = Option.iter @~ forest.={uri} in
  match Tree.document tree with
  | None -> assert false
  | Some doc ->
    let updated =
      let path = Lsp.Uri.to_path lsp_uri in
      let source = `File path in
      Tree.Loaded.create ~source
      @@ Lsp.Text_document.apply_content_changes doc params.contentChanges
    in
    forest.={uri} <- Tree updated;
    Lsp_state.modify (fun ({forest; _} as lsp_state) ->
        let new_forest =
          Driver.run_until_done ~bail:false (Action.Parse lsp_uri) forest
        in
        {lsp_state with forest = new_forest});
    Diagnostics.compute updated.tree
