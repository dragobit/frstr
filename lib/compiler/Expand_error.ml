open Forester_core

type error =
  | Import_not_found of URI.t
  | Unresolved_identifier
  | Unresolved_xmlns
[@@deriving show]

type t = {range: Range.t option; error: error} [@@deriving show]

let import_not_found ~range uri = {range; error = Import_not_found uri}
let unresolved_identifier ~range = {range; error = Unresolved_identifier}
let unresolved_xmlns ~range = {range; error = Unresolved_xmlns}

open Grace
open Diagnostic

let render {range; error} =
  let msg =
    match error with
    | Import_not_found _uri -> Message.createf {|import not found |}
    | _ -> Message.createf ""
  in
  let labels =
    Option.fold ~none:[]
      ~some:(fun range -> [Label.createf ~range ~priority:Primary ""])
      range
  in
  Diagnostic.create Error ~labels msg
