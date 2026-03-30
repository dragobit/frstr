(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_test
open Testables
open Forester_core
open Forester_compiler

let test_parsing () =
  Alcotest.(check @@ result config unit)
    "is the same"
    (ok
       Config.
         {
           trees = ["trees"];
           assets = [];
           url = URI.of_string_exn "https://www.forester-notes.org/";
           home = URI.of_string_exn "https://www.forester-notes.org/index/";
           foreign =
             [
               {
                 path = "foreign/forest.json";
                 route_locally = true;
                 include_in_manifest = true;
               };
             ];
           theme = Some "theme";
         })
    begin
      Result.map_error (Fun.const ())
      @@ Config_parser.parse_forest_config_string
           {|
        [forest]
        trees = ["trees"]
        foreign = [{path = "foreign/forest.json"}]
        url = "https://www.forester-notes.org/"
        home = "index"
        theme = "theme"
        |}
    end

let test_missing_fields () =
  Alcotest.(check config)
    "is the same"
    Config.
      {
        trees = ["trees"];
        assets = [];
        foreign = [];
        url = URI.of_string_exn "/";
        home = URI.of_string_exn "/index/";
        theme = None;
      }
    (Result.get_ok
    @@ Config_parser.parse_forest_config_string
         {|
        [forest]
        trees = ["trees"]
        url = "/"
        |}
    )

let test_uninterpreted_fields () = ()

let () =
  let open Alcotest in
  Logs.set_level (Some Debug);
  Logs.set_reporter (Logs.format_reporter ());
  run "Config parsing"
    [
      ( "example config works",
        [test_case "it parses correctly" `Quick test_parsing] );
      ( "can parse config with missing fields",
        [test_case "" `Quick test_missing_fields] );
      ( "warns when encountering uninterpreted fields",
        [test_case "" `Quick test_uninterpreted_fields] );
    ]
