type 'a t =
  | Parse_error of {range: Grace.Range.t; msg: string}
  | Using_default of string list * 'a
  | Unknown_option of string list
  | Invalid_url of string
  | No_path_in_foreign_table
  | Missing_dir of string
  | Missing_file of string
  | Todo
[@@deriving show]

let unknown_options opts = Unknown_option opts

let severity = function
  | Using_default _ | Unknown_option _ -> Grace.Diagnostic.Severity.Warning
  | Missing_dir _ | Missing_file _ | No_path_in_foreign_table | Invalid_url _
  | Todo | Parse_error _ ->
    Error
