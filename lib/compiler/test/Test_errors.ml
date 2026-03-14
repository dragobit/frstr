(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Forester_compiler
open Forester_test
open Testables

module type Source = sig
  val v : Grace.Source.t
end

let source str = `String Grace.Source.{name = None; content = str}

let parse_string str =
  let lexbuf = Lexing.from_string str in
  let source = source str in
  let res = Parse.parse source lexbuf in
  Result.map strip_code res

let raw_trees =
  [
    {path = "parse_error.tree"; content = "\\})--aa]jv"};
    {path = "import_error.tree"; content = {|\import{nonexistent}|}};
  ]

let () =
  let@ env = Eio_main.run in
  let config = Config.default () in
  let test () =
    let@ tmp_dir = with_test_forest ~env ~raw_trees ~config in
    Sys.chdir (Eio.Path.native_exn tmp_dir);
    let forest = Driver.batch_run ~env ~config ~dev:false ~config_path:"" in
    Alcotest.(check @@ list action)
      ""
      [
        Load_all_configured_dirs;
        Parse_all;
        Build_import_graph;
        Expand_all;
        Eval_all;
        Run_jobs [];
        Done;
      ]
      (List.rev forest.history);
    Alcotest.(check int) "" 1 (URI.Tbl.length forest.diagnostics)
  in
  let open Alcotest in
  run "verify error reporting"
    [
      ("parsing", [test_case "nonexistent tree" `Quick test]);
      (* "expanding", *)
      (* [ *)
      (* ]; *)
      (* "evaluating", *)
      (* [ *)
      (* ]; *)
      (* "driver", *)
      (* []; *)
    ]
