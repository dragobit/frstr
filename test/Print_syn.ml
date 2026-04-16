open Forester_core
open Forester_parser
open Forester_compiler

let () =
  let@ env = Eio_main.run in
  let filename = Sys.argv.(1) in
  let result = Parse.parse_file filename in
  let forest = State.make ~env ~dev:true ~config:Config.(default ()) () in
  match result with
  | Ok code ->
    let tree = Tree.Parsed.create ~source:(`File filename) code in
    let Tree.{tree; _}, _ = Expand.(expand_tree ~forest tree) in
    Format.printf "%a@." Syn.pp tree.nodes
  | Error _ -> assert false
