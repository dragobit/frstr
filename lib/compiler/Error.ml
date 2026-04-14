open Forester_core
open Forester_parser

open struct
  module T = Types
end

type t =
  | Eval_error of Eval_error.t
  | Expand_error of Expand_error.t
  | Parse_error of Parse.error
  | Io_error of Eio_util.IO_error.t
  | Configuration_error of string list Config_error.t
  | LaTeX_error of latex_error
  | Duplicate_tree of URI.t
  | Unlinked_attribution_warning of unlinked_attribution_warning
  | Broken_link of T.(content link)
  | Broken_transclusion of T.transclusion
  | Cant_eval_anonymous_tree
  | Failed_to_load_foreign_blob of string
  | Failed_to_parse_foreign_blob of string
  | Failed_to_add_edge of Vertex.t * Vertex.t
  | Unknown_error of string

and latex_error = {range: Grace.Range.t; msg: string}

(* There are only a couple of situations I can think of where it makes sense to
   have this error without a range:
     - In the server, if the user enters a nonexistent link via the url bar.
     - The case of a typo should actually be covered by the Broken_link error.
     - ... any others? 
  *)
and resource_not_found = {uri: URI.t; range: Range.t option}

and unlinked_attribution_warning = {
  role: T.attribution_role;
  range: Range.t option;
}

let tex_range {range; _} = range
let latex_error ~range msg = {range; msg}
let of_tex_error e = LaTeX_error e

let unlinked_attribution_warning ~range role =
  Unlinked_attribution_warning {range; role}
let broken_transclusion t = Broken_transclusion t
let broken_link t = Broken_link t
let duplicate_tree ~uri = Duplicate_tree uri
let failed_to_add_edge v w = Failed_to_add_edge (v, w)
let cant_eval_anonymous_tree = Cant_eval_anonymous_tree
let unknown_error str = Unknown_error str
let failed_to_load_foreign_blob str = Failed_to_load_foreign_blob str
let failed_to_parse_foreign_blob str = Failed_to_parse_foreign_blob str

module Collect_errors = Algaeff.Sequencer.Make (struct
  (* hack to avoid cyclic type error *)
  type error = t
  type t = error
end)

let collect = Collect_errors.run
let yield = Collect_errors.yield

let parse_error err = Parse_error err
let expand_error err = Expand_error err
let eval_error err = Eval_error err
let io_error exn = Io_error exn
let config_error exn = Configuration_error exn

let yield_eval_error = eval_error >>> Collect_errors.yield
let yield_expand_error = expand_error >>> Collect_errors.yield

open Grace
open Diagnostic

let empty_label ~range = Diagnostic.Label.createf ~range ~priority:Primary ""

let fold_range ~range msg =
  Option.fold range
    ~some:(fun range -> [Label.create ~priority:Primary ~range msg])
    ~none:[]

let render_type_error ~range Eval_error.{got; expected} =
  let show_value : Value.t -> string = function
    | Value.Content _ -> "content"
    | Value.Clo (_, _, _) -> "a function"
    | Value.Dx_prop _ -> "a datalog proposition"
    | Value.Dx_sequent _ -> "a datalog sequent"
    | Value.Dx_query _ -> "a datalog query"
    | Value.Dx_var _ -> "a datalog variable"
    | Value.Dx_const _ -> "a datalog constant"
    | Value.Sym _ -> "a symbol"
    | Value.Obj _ -> "an object"
  in
  let labels =
    range
    |> Option.fold ~none:[] ~some:(fun range ->
        match got with
        | Some (Clo _) ->
          [
            Label.createf ~range ~priority:Primary
              "This is a function. Did you forget to provide some arguments?";
          ]
        | Some (Obj _) ->
          [
            Label.createf ~range ~priority:Primary
              "This is an object. Did you forget to bind this object to an \
               identifier?";
          ]
        | Some got ->
          [Label.createf ~range ~priority:Primary "this is %s" (show_value got)]
        | None -> [])
  in
  let got_note =
    match range with
    | None ->
      Option.fold got
        ~some:(fun got -> [Message.createf "this is %s" (show_value got)])
        ~none:[]
    | Some _ -> []
  in
  let notes =
    match expected with
    | [] -> []
    | [x] -> [Message.createf "expected %s" Eval_error.(show_expectation x)]
    | xs ->
      [
        Message.createf "expected one of @[<v2>[ %a ]@]"
          Format.(pp_print_list Eval_error.pp_expected_value)
          xs;
      ]
  in
  let msg = Message.createf "mismatched type" in
  Diagnostic.create Error ~code:`Type_error ~labels ~notes:(got_note @ notes)
    msg

(*
          Diagnostic.Label.createf ~range ~priority:Diagnostic.Priority.Primary
            "this value is of type %s, but expected something of type %a" got
            (Format.pp_print_list Eval_error.pp_expected_value)
            expected;
            *)

let render_eval_error Eval_error.{error; range} =
  let default_labels =
    Option.fold ~none:[] ~some:(fun range -> [empty_label ~range]) range
  in
  match error with
  | Type_error err -> render_type_error ~range err
  | Invalid_URI _ -> Diagnostic.createf Error ~labels:[] ~notes:[] ""
  | Invalid_date _ ->
    Diagnostic.createf ~labels:default_labels Error "Invalid date"
  | Unbound_variable _ ->
    Diagnostic.createf ~labels:default_labels Error "unbound variable"
  | No_current_uri ->
    Diagnostic.createf ~labels:default_labels Error "no current uri"
  | Missing_arguments _ ->
    Diagnostic.createf ~labels:default_labels Error "missing arguments"
  | Unbound_method _ ->
    Diagnostic.createf ~labels:default_labels Error "unbound method"
  | Unbound_fluid_symbol _ ->
    Diagnostic.createf ~labels:default_labels Error "unbound fluid symbol"
  | Asset_error _ ->
    Diagnostic.createf ~labels:default_labels Error "asset error"
  | Unresolved_identifier {suggestions; path} ->
    Diagnostic.createf Error
      ~labels:
        (Option.fold ~none:[] ~some:(fun range -> [empty_label ~range]) range)
      ~notes:suggestions "unresolved identifier %a" Trie.pp_path path

let render_parse_error Parse.{range; msg} =
  let labels = [empty_label ~range] in
  Diagnostic.createf Error ~code:`Parse_error ~labels "%s" msg

let render_resource_not_found ({range; _} : resource_not_found) =
  let labels =
    Option.fold ~none:[] ~some:(fun range -> [empty_label ~range]) range
  in
  Diagnostic.createf ~labels Error ""

let render_io_error _ = Diagnostic.createf Error "io_error"

let render_config_error (error : string list Config_error.t) =
  match error with
  | Parse_error {range = _; msg = _} -> Diagnostic.createf Error "parse_error"
  | Using_default (_, _) -> Diagnostic.createf Error "using default"
  | Unknown_option option ->
    Diagnostic.createf Warning ~code:`Config_error "unknown options %a"
      Format.(
        pp_print_list ~pp_sep:(fun out _ -> fprintf out ".") pp_print_string)
      option
  | Invalid_url _ -> Diagnostic.createf Error "invalid url"
  | No_path_in_foreign_table ->
    Diagnostic.createf Error "no path in foreign table"
  | Missing_dir s ->
    Diagnostic.createf ~code:`Config_error Error "directory %s does not exist" s
  | Missing_file s ->
    Diagnostic.createf ~code:`Config_error Error "file %s does not exist" s

let render_latex_error ({range; msg} : latex_error) =
  Diagnostic.create Error
    ~labels:[Label.createf ~range ~priority:Primary ""]
    Message.(create msg)

let render_broken_transclusion (t : T.transclusion) =
  Diagnostic.(
    createf Warning
      ~labels:
        (Option.fold t.range ~none:[] ~some:(fun range ->
             [Label.createf ~range ~priority:Primary "This tree was not found"]))
      "Broken transclusion %a" URI.pp t.href)

let render_broken_link (link : _ T.link) =
  Diagnostic.(
    createf Warning
      ~labels:
        (Option.fold link.range ~none:[] ~some:(fun range ->
             [Label.createf ~range ~priority:Primary "This tree was not found"]))
      "Broken link %a" URI.pp link.href)

let render_unlinked_attribution_warning
    ({range; role} : unlinked_attribution_warning) =
  let corrected_attribution_code =
    match role with
    | Author -> "\\author/literal"
    | Contributor -> "\\contributor/literal"
  in
  Diagnostic.createf Error
    ~labels:
      (fold_range ~range
         Message.(
           createf
             "Expected valid URI in attribution. Use `%s` instead if you \
              intend an unlinked attribution."
             corrected_attribution_code))
    "Unlinked attribution"

let render = function
  | Cant_eval_anonymous_tree -> failwith "todo: can't eval"
  | Eval_error error -> render_eval_error error
  | Expand_error error -> Expand_error.render error
  | Parse_error error -> render_parse_error error
  | Io_error error -> render_io_error error
  | Configuration_error error -> render_config_error error
  | LaTeX_error error -> render_latex_error error
  | Duplicate_tree uri ->
    Diagnostic.createf Error "duplicate tree %a" URI.pp uri
  | Broken_link link -> render_broken_link link
  | Broken_transclusion t -> render_broken_transclusion t
  | Unlinked_attribution_warning w -> render_unlinked_attribution_warning w
  | Failed_to_load_foreign_blob _ -> failwith "failed to load foreign blob"
  | Failed_to_parse_foreign_blob _ -> failwith "failed to parse foreign bob"
  | Failed_to_add_edge (_, _) -> failwith "failed to add edge"
  | Unknown_error _ -> failwith "unknown error"

(*
    let corrected = "\\tag/content" in
    Diagnostic.createf Error
      "Expected valid URI in tag. Use `%s` instead if you intend an unlinked \
       attribution."
      corrected
      *)

let print_diagnostic =
  let config =
    Grace_ansi_renderer.Config.{default with num_contextual_lines = 3}
  in
  let code_to_string = function
    | `Config_error -> "config_error"
    | `Type_error -> "type_error"
    | `Parse_error -> "parse_error"
  in
  Format.printf "%a@."
    Grace_ansi_renderer.(pp_diagnostic ~config ~code_to_string)

let print error = print_diagnostic (render error)

let is_fatal = function
  | Broken_link _ | Broken_transclusion _ -> false
  | Eval_error _ | Expand_error _ | Parse_error _ | Io_error _
  | Configuration_error _ | LaTeX_error _ | Unlinked_attribution_warning _
  | Cant_eval_anonymous_tree | Duplicate_tree _ | Failed_to_load_foreign_blob _
  | Failed_to_parse_foreign_blob _
  | Failed_to_add_edge (_, _)
  | Unknown_error _ ->
    true

let print_config_error error = print @@ config_error error
