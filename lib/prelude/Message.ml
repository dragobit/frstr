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

type t =
  | Import_not_found
  | Invalid_URI
  | Asset_has_no_content_address
  | Asset_not_found
  | Current_tree_has_no_uri
  | Duplicate_tree
  | Parse_error
  | Unbound_method
  | Type_warning
  | Type_error
  | Unbound_fluid_symbol
  | Unbound_variable
  | Unresolved_identifier
  | Unresolved_xmlns
  | Reference_error
  | Unhandled_case
  | Transclusion_loop
  | Internal_error
  | Configuration_error
  | Initialization_warning
  | Routing_error
  | Profiling
  | External_error
  | Resource_not_found
  | Broken_link
  | IO_error
  | Log
  | Missing_argument
  | Uninterpreted_config_options
  | Using_default_option
  | Required_config_option
[@@deriving show]

let default_severity : t -> Diagnostic.Severity.t = function
  | Import_not_found -> Error
  | Unresolved_identifier -> Warning
  | Unresolved_xmlns -> Error
  | Invalid_URI -> Error
  | Unbound_method -> Error
  | Asset_has_no_content_address -> Error
  | Asset_not_found -> Error
  | Current_tree_has_no_uri -> Error
  | Reference_error -> Error
  | Duplicate_tree -> Error
  | Parse_error -> Error
  | Type_error -> Error
  | Type_warning -> Warning
  | Unbound_fluid_symbol -> Error
  | Unbound_variable -> Error
  | Unhandled_case -> Bug
  | Transclusion_loop -> Error
  | Internal_error -> Bug
  | Configuration_error -> Error
  | Initialization_warning -> Warning
  | Routing_error -> Error
  | Profiling -> Note
  | External_error -> Error
  | Log -> Note
  | Resource_not_found -> Error
  | Broken_link -> Warning
  | IO_error -> Error
  | Missing_argument -> Error
  | Uninterpreted_config_options -> Warning
  | Using_default_option -> Note
  | Required_config_option -> Error

let to_string : t -> string = function
  | Import_not_found -> "import_not_found"
  | Invalid_URI -> "invalid_uri"
  | Asset_has_no_content_address ->
    "asset_not_found"
    (* This is taken from the original wording 
       is very confusing.*)
  | Asset_not_found -> "asset_not_found"
  | Current_tree_has_no_uri -> "current_tree_has_no_uri"
  | Duplicate_tree -> "duplicate_tree"
  | Parse_error -> "parse_error"
  | Unbound_method -> "unbound_method"
  | Type_warning -> "type_warning"
  | Type_error -> "type_error"
  | Unbound_fluid_symbol -> "unbound_fluid_symbol"
  | Unbound_variable -> "Unbound_variable"
  | Unresolved_xmlns -> "unresolved_xmlns"
  | Unresolved_identifier -> "unresolved_identifier"
  | Reference_error -> "reference_error"
  | Unhandled_case -> "unhandled_case"
  | Transclusion_loop -> "transclusion_loop"
  | Internal_error -> "internal_error"
  | Configuration_error -> "configuration_error"
  | Initialization_warning -> "initialization_warning"
  | Routing_error -> "routing_error"
  | Profiling -> "profiling"
  | External_error -> "external_error"
  | Resource_not_found -> "resource_not_found"
  | Broken_link -> "broken_link"
  | IO_error -> "io_error"
  | Log -> "log"
  | Missing_argument -> "missing_argument"
  | Uninterpreted_config_options -> "unknown_config_option"
  | Using_default_option -> "using_default_option"
  | Required_config_option -> "required_config_option"
