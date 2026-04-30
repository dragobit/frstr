open Forester_core
open Forester_frontend
open Forester_compiler

module M = URI.Map
module T = Types
module EP = Eio.Path

let () = Logs.set_level (Some Debug)

let () =
  Logs.set_reporter (Logs_fmt.reporter ());
  let@ env = Eio_main.run in
  let config = Config.(default ~url:docs_url) () in
  let forest = Driver.batch_run ~env ~config ~dev:false in
  let syndication =
    let blob_uri = URI.append_path_component Config.docs_url "index" in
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
                    Var "X"; Const (T.Content_vertex (T.Content [T.Text "docs"]));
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
