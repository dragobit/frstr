open Forester_prelude
open Grace
open Grace_ansi_renderer

let print_warning :
    ?notes:Diagnostic.Message.t list ->
    ?labels:Diagnostic.Label.t list ->
    ?code:'code ->
    (error, error) Diagnostic.format ->
    unit =
 fun ?notes ?labels ?code ->
  Diagnostic.createf Warning ?notes ?labels ?code
  >>> Format.printf "%a@."
        (pp_diagnostic ~code_to_string:Message.to_string ?config:None)
