open Forester_core
open Forester_parser

open struct
  module T = Types
end

(* TODO: This just exists while the refactor is WIP *)
type flex_error =
  [ `Has_no_code of URI.t
  | `Cant_eval_anonymous_tree
  | `Failed_to_load_foreign_blob of string
  | `Failed_to_parse_foreign_blob of string
  | `Failed_to_add_edge of (exn[@printer Eio.Exn.pp])
  | `Unknown_error of string ]

type latex_error = {range: Grace.Range.t option; msg: string}

(* There are only a couple of situations I can think of where it makes sense to
   have this error without a range:
     - In the server, if the user enters a nonexistent link via the url bar.
     - The case of a typo should actually be covered by the Broken_link error.
     - ... any others? 
  *)
type resource_not_found = {uri: URI.t; range: Range.t option}

type t =
  | Eval_error of Eval_error.t
  | Expand_error of Expand_error.t
  | Parse_error of Parse.parse_error
  | Internal_error of flex_error
  | Resource_not_found of resource_not_found
  | Io_error of Eio_util.IO_error.t
  | Configuration_error of string list Config_error.t
  | LaTeX_error of latex_error
  | Duplicate_tree of URI.t
  | Literal_attribution_warning
  | Unlinked_attribution_warning of {
      role: T.attribution_role;
      range: Range.t option;
    }
  | Broken_link of T.(content link)
  | Broken_transclusion of T.transclusion

module Collect_errors = Algaeff.Sequencer.Make (struct
  (* hack to avoid cyclic type error *)
  type error = t
  type t = error
end)

let collect = Collect_errors.run
let yield = Collect_errors.yield

let of_parse_error err = Parse_error err
let of_expand_error err = Expand_error err
let of_eval_error err = Eval_error err
let of_io_error exn = Io_error exn
let of_internal_error exn = Internal_error exn
let of_config_error exn = Configuration_error exn

let yield_eval_error = of_eval_error >>> Collect_errors.yield
let yield_expand_error = of_expand_error >>> Collect_errors.yield

open Grace
open Diagnostic

let empty_label ~range = Diagnostic.Label.createf ~range ~priority:Primary ""

let fold_range ~range msg =
  Option.fold range
    ~some:(fun range -> [Label.create ~priority:Primary ~range msg])
    ~none:[]

let fold_empty_label ~range =
  Option.fold range ~some:(fun range -> [empty_label ~range]) ~none:[]

let render_type_error ~range Eval_error.{got; expected} =
  let labels =
    range
    |> Option.fold ~none:[] ~some:(fun range ->
        match got with
        | Some (Value.Clo _) ->
          [
            Label.createf ~range ~priority:Primary
              "This is a function. Did you forget to provide some arguments?";
          ]
        | Some got ->
          [
            Label.createf ~range ~priority:Primary "this value is of type %a"
              Value.pp got;
          ]
        | None -> [])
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
  Diagnostic.create Error ~code:`Type_error ~labels ~notes msg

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
  | Unbound_variable _ | No_current_uri | Missing_arguments _ | Unbound_method _
  | Unbound_fluid_symbol _ | Asset_error _ | Broken_transclusion _ ->
    Diagnostic.createf Error ~labels:[] ~notes:[] "todo: render_eval_error"
  | Unresolved_identifier {suggestions; path} ->
    Diagnostic.createf Error
      ~labels:
        (Option.fold ~none:[] ~some:(fun range -> [empty_label ~range]) range)
      ~notes:suggestions "unresolved identifier %a" Trie.pp_path path

(*
      let corrected_attribution_code =
        match role with
        | Author -> "\\author/literal"
        | Contributor -> "\\contributor/literal"
      in
      *)

let render_parse_error Parse.{range; msg} =
  let labels = [empty_label ~range] in
  Diagnostic.createf Error ~code:`Parse_error ~labels "%s" msg

let render_internal_error _ =
  ignore @@ failwith "todo: internal error";
  Diagnostic.createf Bug
    "Please report this bug at <~jonsterling/forester-discuss@lists.sr.ht>"

let resource_not_found {range; _} =
  let labels =
    Option.fold ~none:[] ~some:(fun range -> [empty_label ~range]) range
  in
  Diagnostic.createf ~labels Error ""

let render_io_error _ = Diagnostic.createf Error "io_error"

let render_config_error (error : string list Config_error.t) =
  match error with
  | Parse_error {range = _; msg = _} -> Diagnostic.createf Error "parse_error"
  | Using_default (_, _) -> Diagnostic.createf Error "using default"
  | Unknown_options options ->
    Diagnostic.createf Warning ~code:`Config_error "unknown options %a"
      Format.(pp_print_list pp_print_string)
      options
  | Invalid_url _ -> Diagnostic.createf Error "invalid url"
  | No_path_in_foreign_table ->
    Diagnostic.createf Error "no path in foreign table"
  | Missing_dir s ->
    Diagnostic.createf ~code:`Config_error Error "directory %s does not exist" s
  | Missing_file s ->
    Diagnostic.createf ~code:`Config_error Error "file %s does not exist" s
  | Todo -> Diagnostic.createf Error "todo"

let render_latex_error _ = Diagnostic.createf Error "todo"
let duplicate_tree _ = Diagnostic.createf Error "todo"

let broken_transclusion (t : T.transclusion) =
  Diagnostic.(
    createf Warning
      ~labels:
        (Option.fold t.range ~none:[] ~some:(fun range ->
             [Label.createf ~range ~priority:Primary "This tree was not found"]))
      "Broken transclusion %a" URI.pp t.href)

let broken_link (link : _ T.link) =
  Diagnostic.(
    createf Warning
      ~labels:
        (Option.fold link.range ~none:[] ~some:(fun range ->
             [Label.createf ~range ~priority:Primary "This tree was not found"]))
      "Broken link %a" URI.pp link.href)

let render = function
  | Eval_error error -> render_eval_error error
  | Expand_error error -> Expand_error.render error
  | Parse_error error -> render_parse_error error
  | Internal_error error -> render_internal_error error
  | Resource_not_found uri -> resource_not_found uri
  | Io_error error -> render_io_error error
  | Configuration_error error -> render_config_error error
  | LaTeX_error error -> render_latex_error error
  | Duplicate_tree uri -> duplicate_tree uri
  | Broken_link link -> broken_link link
  | Broken_transclusion t -> broken_transclusion t
  | Unlinked_attribution_warning {range; role} ->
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
  | Literal_attribution_warning -> Diagnostic.createf Error "todo"

(*
    let corrected = "\\tag/content" in
    Diagnostic.createf Error
      "Expected valid URI in tag. Use `%s` instead if you intend an unlinked \
       attribution."
      corrected
      *)

(*
  let severity = function
    | Eval_error _ -> Diagnostic.Severity.Error
    | _ -> Error
  in
  let msg = Diagnostic.Message.createf "Hello" in
  let severity = severity err in
  Diagnostic.create ~code:err severity msg
  *)

let print error =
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
    (render error)

let is_fatal = function
  | Broken_link _ | Broken_transclusion _ -> false
  | Eval_error _ | Expand_error _ | Parse_error _ | Internal_error _
  | Resource_not_found _ | Io_error _ | Configuration_error _ | LaTeX_error _
  | Unlinked_attribution_warning _ | Literal_attribution_warning
  | Duplicate_tree _ ->
    true

let print_config_error error = print @@ of_config_error error
