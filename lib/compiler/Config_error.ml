type 'a t =
  | Parse_error of {range: Grace.Range.t; msg: string}
  | Using_default of string list * 'a
  | Unknown_options of string list
  | Invalid_url of string
  | No_path_in_foreign_table
  | Missing_dir of string
  | Missing_file of string
  | Todo
[@@deriving show]

let severity = function
  | Using_default _ | Unknown_options _ -> Grace.Diagnostic.Severity.Warning
  | Missing_dir _ | Missing_file _ | No_path_in_foreign_table | Invalid_url _
  | Todo | Parse_error _ ->
    Error

(*
Diagnostic.createf Warning "option [%a] not set, using default %a"
     Format.(
       pp_print_list
         ~pp_sep:(fun fmt () -> fprintf fmt ".")
         pp_print_string)
     k pp_value value;
*)

let pp_dirlist fmt key =
  Format.(
    fprintf fmt "[%a]"
      (pp_print_list ~pp_sep:(fun fmt () -> fprintf fmt "; ") pp_print_string)
      key)
