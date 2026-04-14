open Forester_parser
open Forester_core

let () =
  let filename = Sys.argv.(1) in
  let result = Parse.parse_file filename in
  match result with
  | Ok code -> Format.printf "%a@." Code.pp code
  | Error _ -> assert false
