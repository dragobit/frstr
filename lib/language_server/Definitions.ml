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

let compute (params : L.DefinitionParams.t) =
  let Lsp_state.{forest; _} = Lsp_state.get () in
  let base = State.base forest in
  let uri = URI.of_lsp_uri ~base params.textDocument.uri in
  let@ tree = Option.bind forest.={uri} in
  let@ nodes = Option.bind Tree.(Option.map Parsed.nodes @@ code tree) in
  let@ {value = str; _} =
    Option.bind @@ Analysis.addr_at ~position:params.position nodes
  in
  let uri = URI.named_uri ~base str in
  let@ lsp_uri = Option.map @~ Option.bind forest.={uri} Tree.lsp_uri in
  let range =
    L.Range.create ~start:{character = 1; line = 0}
      ~end_:{character = 1; line = 0}
  in
  `Location [L.Location.{uri = lsp_uri; range}]
