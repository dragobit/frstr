(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open struct
  module L = Lsp.Types
end

open Forester_core
open Grace

module L = Lsp.Types

let lsp_pos_of_range (range : Range.t) : L.Position.t =
  let open Grace_source_reader in
  let source = open_source @@ Range.source range in
  let start, stop = Range.split range in
  let start_line = Line.of_byte_index source start in
  let line = (start_line.idx :> int) in
  let line_start = Line.start start_line in
  let character = slicei source line_start start |> String.length in
  L.Position.create ~line ~character

let lsp_range_of_range (range : Range.t) : L.Range.t =
  let open Grace_source_reader in
  Grace_source_reader.with_reader @@ fun () ->
  let source = open_source @@ Range.source range in
  let start, stop = Range.split range in
  let start_line = Line.of_byte_index source start in
  let stop_line = Line.of_byte_index source stop in
  let start =
    let line = (start_line.idx :> int) + 1 in
    let line_start = Line.start start_line in
    let character = Line.column_offset ~in_:source start_line start in
    L.Position.create ~line ~character
  in
  let end_ =
    let line = (stop_line.idx :> int) in
    let line_start = Line.start stop_line in
    let character = slicei source line_start stop |> String.length in
    L.Position.create ~line ~character
  in
  L.Range.create ~start ~end_

let location_of_range loc =
  let source = Range.source loc in
  match source with
  | `String _ -> failwith "todo: source of string"
  | `Reader _ -> failwith "todo: source of reader"
  | `File path ->
    let uri = Lsp.Uri.of_path path in
    Option.some @@ L.Location.{range = lsp_range_of_range loc; uri}

module Diagnostic = struct
  let lsp_severity_of_severity : Diagnostic.Severity.t -> L.DiagnosticSeverity.t
      = function
    | Help -> Hint
    | Note -> Information
    | Warning -> Warning
    | Error -> Error
    | Bug -> Error
end
