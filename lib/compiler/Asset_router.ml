(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core

let router : (string, URI.t) Hashtbl.t = Hashtbl.create 100

module Error = struct
  type error = Not_found of string | No_content_address | Failed_to_hash
  [@@deriving show]
  type t = {range: Range.t; error: error}
  let failed_to_hash ~range = error {range; error = Failed_to_hash}
  let no_content_address ~range = error {range; error = No_content_address}
end

open Error

let normalize ~range source_path =
  try Ok (Unix.realpath source_path)
  with Unix.Unix_error (e, _, m) ->
    error
    @@ {
         range;
         error = Not_found (Format.asprintf "%s: %s" (Unix.error_message e) m);
       }

let install ~(config : Config.t) ~range ~source_path ~content =
  let open Result.Syntax in
  let* normalized = normalize ~range source_path in
  match Hashtbl.find_opt router normalized with
  | Some uri -> Ok uri
  | None -> (
    match
      Multihash_digestif.of_cstruct `Sha3_256 (Cstruct.of_string content)
    with
    | Error _ -> failed_to_hash ~range
    | Ok hash ->
      let cid = Cid.v ~version:`Cidv1 ~codec:`Raw ~base:`Base32 ~hash in
      let cid_str = Cid.to_string cid in
      let ext = Filename.extension normalized in
      let uri = URI.named_uri ~base:config.url (cid_str ^ ext) in
      Hashtbl.add router normalized uri;
      ok uri)

let uri_of_asset ~range ~source_path () =
  let open Result.Syntax in
  let* normalized = normalize ~range source_path in
  match Hashtbl.find_opt router normalized with
  | Some uri -> ok uri
  | None -> no_content_address ~range
