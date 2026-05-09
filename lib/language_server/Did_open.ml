(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_core
open Forester_compiler
open State.Syntax

open struct
  module L = Lsp.Types
end

let compute (params : L.DidOpenTextDocumentParams.t) =
  let lsp_uri = params.textDocument.uri in
  let path = Lsp.Uri.to_path lsp_uri in
  let Lsp_state.{forest; _} = Lsp_state.get () in
  let document = Lsp.Text_document.make ~position_encoding:`UTF16 params in
  let uri = URI.of_lsp_uri ~base:forest.config.url lsp_uri in
  let source : Tree.source =
    if try Sys.is_regular_file path with _ -> false then `File path
    else `String {name = Some path; content = Lsp.Text_document.text document}
  in
  forest.={uri} <- Tree (Tree.Loaded.create ~source document);
  Lsp_state.modify (fun ({forest; _} as lsp_state) ->
      let new_forest =
        Driver.run_until_done ~bail:false (Action.Parse lsp_uri) forest
      in
      {lsp_state with forest = new_forest});
  Diagnostics.compute document
