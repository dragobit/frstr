(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Forester_compiler
open Alcotest

type severity = Grace.Diagnostic.Severity.t =
  | Help
  | Note
  | Warning
  | Error
  | Bug
[@@deriving show]

let message = testable Message.pp ( = )
let delim = testable Forester_core.pp_delim ( = )
let code = testable Forester_core.Code.pp ( = )
let code_node = testable Forester_core.Code.pp_node ( = )
let syn_node = testable Forester_core.Syn.pp_node ( = )
let syn = testable Syn.pp ( = )
let eval_result = testable Eval.pp_eval_result ( = )
let path = testable Trie.pp_path ( = )
let data = testable Syn.pp_resolver_data ( = )
let diagnostic : Message.t Grace.Diagnostic.t testable =
  testable
    Grace_ansi_renderer.(
      pp_diagnostic ?config:None ~code_to_string:Message.to_string)
    ( = )

let uri = testable URI.pp URI.equal
let config = Alcotest.testable Config.pp ( = )

let document =
  let pp fmt t = Format.pp_print_string fmt (Lsp.Text_document.text t) in
  testable pp ( = )

let tree = testable Code.pp_tree ( = )
let content = testable Types.pp_content ( = )
let action = testable Action.pp ( = )
let completion_type = testable Forester_lsp.Completion.pp_completion ( = )
