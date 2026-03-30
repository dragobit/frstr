open Forester_core
open Forester_compiler

let () =
  let@ env = Eio_main.run in
  match Config_parser.parse_forest_config_file ~env Sys.argv.(1) with
  | Ok _ -> ()
  | Error d -> List.iter Error.(of_config_error >>> print) d
