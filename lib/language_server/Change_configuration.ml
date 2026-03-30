(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_compiler

open struct
  module L = Lsp.Types
  module RPC = Jsonrpc
end

(* TODO: set up json conversions for forester config*)
let compute (params : L.DidChangeConfigurationParams.t) =
  Lsp_state.modify @@ fun ({forest; _} as state) ->
  let env = forest.env in
  match params.settings with
  | `Assoc xs -> begin
    match List.assoc_opt "configuration_file" xs with
    | Some (`String f) -> begin
      match Config_parser.parse_forest_config_file ~env f with
      | Ok config -> {state with forest = {state.forest with config}}
      | Error _ -> state
    end
    | _ ->
      Eio.traceln "invalid value for configuration_file";
      state
    (* RPC.Response.Error.raise *)
    (*   ( *)
    (*     RPC.Response.Error.make *)
    (*       ~code: InvalidRequest *)
    (*       ~message: "invalid value for configuration_file" *)
    (*       () *)
    (*   ) *)
  end
  | json ->
    Eio.traceln "unknown configuration value %a" Yojson.Safe.pp json;
    state
