open Forester_prelude
open Forester_core
open Forester_frontend
open Forester_compiler

module M = URI.Map
module T = Types
module EP = Eio.Path

let () = Logs.set_level (Some Debug)

let index : Tree.t URI.Tbl.t = URI.Tbl.create 100

let () =
  Logs.set_reporter (Logs_fmt.reporter ());
  let@ env = Eio_main.run in
  let@ () = Reporter.easy_run in
  let dev = true in
  let config =
    Config.default ~url:(URI.of_string_exn "http://forester-docs") ()
  in
  let init = State.make ~env ~config ~dev ~index () in
  let forest =
    init
    |> Driver.force
         [
           Load_all_configured_dirs;
           Parse_all;
           Build_import_graph;
           Expand_all;
           Eval_all;
         ]
  in
  let syndication =
    let blob_uri = URI.of_string_exn "http://forester-docs/index" in
    let query =
      Datalog_expr.
        {
          var = "X";
          positives =
            [
              {
                rel = Builtin_relation.in_host;
                args =
                  [
                    Var "X";
                    Const
                      (T.Content_vertex (T.Content [T.Text "forester-docs"]));
                  ];
              };
            ];
          negatives = [];
        }
    in
    Types.{blob_uri; query}
  in
  let _, json_content =
    List.hd @@ Forester.outputs_for_json_blob_syndication ~forest syndication
  in
  let json_path = EP.(Eio.Stdenv.cwd env / "output" / "docs.json") in
  Eio_util.ensure_context_of_path ~perm:0o755 json_path;
  EP.save ~create:(`Or_truncate 0o644) json_path json_content
