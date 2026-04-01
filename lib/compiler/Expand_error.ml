open Forester_core

type error =
  | Import_not_found of URI.t
  | Unresolved_identifier
  | Unresolved_xmlns of string
[@@deriving show]

type t = {range: Range.t option; error: error} [@@deriving show]

let import_not_found ~range uri = {range; error = Import_not_found uri}
let unresolved_identifier ~range = {range; error = Unresolved_identifier}
let unresolved_xmlns ~range prefix = {range; error = Unresolved_xmlns prefix}

open Grace
open Diagnostic

let render_unresolved_xmlns ~range prefix =
  let notes =
    [
      Message.createf "expected %S to resolve to an XML namespace" prefix;
      Message.createf
        "You may fix this by defining an XML namespace:@.\\xmlns:%s{...}" prefix;
    ]
  in
  let labels =
    Option.fold ~none:[]
      ~some:(fun range -> [Label.createf ~range ~priority:Primary ""])
      range
  in
  Diagnostic.createf Error ~labels ~notes "Unresolved XML namespace"

let render {range; error} =
  match error with
  | Import_not_found _uri -> Diagnostic.createf Error {|import not found |}
  | Unresolved_identifier ->
    Diagnostic.createf Error "todo: Expand_error.render"
  | Unresolved_xmlns prefix -> render_unresolved_xmlns ~range prefix
