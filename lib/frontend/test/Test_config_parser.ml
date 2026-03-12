open Forester_frontend

let () =
  match Config_parser.parse_forest_config_file Sys.argv.(1) with
  | Ok _ -> ()
  | Error d -> Forester_core.Error.print d
