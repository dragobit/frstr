(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Forester_compiler
open Forester_test

open struct
  module T = Types
end

let config = {(Config.default ()) with trees = ["imports"]}
let mk_vertex v = T.Uri_vertex (URI.named_uri ~base:config.url v)
let has_edge g v w = Forest_graph.mem_edge g (mk_vertex v) (mk_vertex w)

let raw_trees =
  [
    {
      path = "index.tree";
      content =
        {|
    \import{1}
    \import{2}
    \import{9}
    \import{10}
    |};
    };
    {path = "1.tree"; content = {||}};
    {path = "2.tree"; content = {|
    \import{3}
    \import{8}
    |}};
    {
      path = "3.tree";
      content =
        {|
    \import{4}
    \import{5}
    \import{6}
    \import{7}
    |};
    };
    {path = "4.tree"; content = {||}};
    {path = "5.tree"; content = {||}};
    {path = "6.tree"; content = {||}};
    {path = "7.tree"; content = {||}};
    {path = "8.tree"; content = {||}};
    {path = "9.tree"; content = {||}};
    {path = "10.tree"; content = {||}};
    {path = "11.tree"; content = {||}};
    {path = "12.tree"; content = {||}};
  ]

let test_import_graph ~env () =
  let@ tmp_dir = with_test_forest ~env ~config ~raw_trees in
  Sys.chdir (Eio.Path.native_exn tmp_dir);
  let forest =
    State.make ~env ~config ~dev:false ()
    |> Driver.run_until_done Load_configured_dirs
  in
  Alcotest.(check bool)
    "has some edges" true
    (List.for_all Fun.id
       [
         List.for_all
           (fun v -> has_edge forest.import_graph v "3")
           ["4"; "5"; "6"; "7"];
         has_edge forest.import_graph "2" "index";
       ])

let () =
  let@ env = Eio_main.run in
  Logs.set_level (Some Debug);
  Logs.set_reporter (Logs_fmt.reporter ());
  let open Alcotest in
  run "Import_graph"
    [
      ( "creating import graph",
        [
          test_case "parsing and creating the import graph" `Quick
            (test_import_graph ~env);
        ] );
    ]
