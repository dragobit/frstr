open Forester_core
open Grace

type expected_value =
  | Content
  | Text
  | Obj
  | Bool
  | Sym
  | Dx_query
  | Dx_sequent
  | Dx_prop
  | Datalog_term
  | Node
  | URI
  | Argument
[@@deriving show]

let show_expectation = function
  | Content -> "some content"
  | Text -> "some text"
  | Obj -> "an object"
  | Bool -> ""
  | Sym -> ""
  | Dx_query -> ""
  | Dx_sequent -> ""
  | Dx_prop -> ""
  | Datalog_term -> ""
  | Node -> ""
  | URI -> ""
  | Argument -> ""

type error =
  | Type_error of type_error
  | Invalid_URI of string
  | Invalid_date of string
  | Unbound_variable of string
  | No_current_uri
  | Missing_arguments of int
  | Unbound_method of string
  | Unbound_fluid_symbol of Symbol.t
  | Unresolved_identifier of Diagnostic.Message.t list
  | Literal_attribution_warning
  | Unlinked_attribution_warning
  | Asset_error of Asset_router.Error.error
  | Broken_transclusion of Types.transclusion
[@@deriving show]

and type_error = {got: Value.t option; expected: expected_value list}
[@@deriving show]

type t = {error: error; range: Range.t option} [@@deriving show]

let of_asset_error : Asset_router.Error.t -> ('a, t) result = function
  | {error; range} -> Result.error {error = Asset_error error; range}

let type_error ~expected ~got ~range =
  error @@ {range; error = Type_error {got; expected}}

let invalid_uri ~range str = error @@ {range; error = Invalid_URI str}
let invalid_date ~range str = error @@ {range; error = Invalid_date str}
let unbound_variable ~range str = error @@ {range; error = Unbound_variable str}
let no_current_uri ~range = error @@ {range; error = No_current_uri}
let missing_argument ~range i = error @@ {range; error = Missing_arguments i}
let unbound_method ~range str = error @@ {range; error = Unbound_method str}
let unbound_fluid_symbol ~range sym =
  error @@ {range; error = Unbound_fluid_symbol sym}
let literal_attribution_warning ~range =
  {range; error = Literal_attribution_warning}
let unlinked_attribution_warning ~range =
  {range; error = Unlinked_attribution_warning}
