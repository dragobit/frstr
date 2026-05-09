(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Forester_compiler
open State.Syntax

open struct
  module L = Lsp.Types
end

let compute ({files} : L.CreateFilesParams.t) =
  Eio.traceln "recieved DidCreateFiles notification";
  Lsp_state.modify @@ fun ({forest; _} as lsp_state) ->
  let env = forest.env in
  Eio.traceln "client created %d files" (List.length files);
  begin
    let@ {uri} = List.iter @~ files in
    let lsp_uri = L.DocumentUri.of_string uri in
    let uri = URI.of_lsp_uri ~base:forest.config.url lsp_uri in
    let path = Eio.Path.(env#fs / L.DocumentUri.to_path lsp_uri) in
    let doc = Phases.load_tree path in
    forest.={uri} <- Tree doc
  end;
  let new_forest = Driver.run_until_done ~bail:false Parse_all forest in
  {lsp_state with forest = new_forest}
