(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
module L = Lsp.Types

(* Reporting diagnostics requires a document URI to publish *)
let guess_uri (d : Reporter.diagnostic) =
  match d with
  | { explanation; _ } ->
    match explanation.loc with
    | None -> None
    | Some loc ->
      match Range.view loc with
      | `End_of_file { source; _ }
      | `Range ({ source; _ }, _) ->
        match source with
        | `String _ -> None
        | `File path ->
          if path <> "" then
            Some (Lsp.Uri.of_path path)
          else None

let last_segment str =
  str
  |> String.split_on_char '/'
  |> List.rev
  |> List.hd
  |> Filename.chop_extension

let path_to_iri ~host str =
  try
    str
    |> last_segment
    |> Iri_scheme.user_iri ~host
  with
    | _ -> Eio.traceln "failed to convert path to iri segment %s" str; exit 1

let uri_to_addr uri =
  try
    uri
    |> Lsp.Uri.to_path
    |> last_segment
  with
    | _ -> Eio.traceln "failed to convert uri to addr %s" (Lsp.Uri.to_path uri); exit 1

let iri_to_addr iri =
  try
    iri
    |> Iri.to_string
    |> String.split_on_char '/'
    |> List.rev
    |> List.hd
  with
    | _ -> Eio.traceln "failed to convert iri to addr %s" (Iri.to_string iri); exit 1

let uri_to_iri
    : host: string -> Lsp.Uri.t -> iri
  = fun ~host uri ->
    uri
    |> uri_to_addr
    |> Iri_scheme.user_iri ~host

let source_path_to_addr p =
  p
  |> Filename.basename
  |> Filename.chop_extension

let start_of_file =
  let beginning = L.Position.create ~character: 0 ~line: 0 in
  L.Range.create ~start: beginning ~end_: beginning
