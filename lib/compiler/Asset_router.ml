(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Message

let router : (string, URI.t) Hashtbl.t = Hashtbl.create 100

let normalize ?range source_path =
  try Ok (Unix.realpath source_path)
  with Unix.Unix_error (e, _, m) ->
    let range = failwith "pass_loc" in
    error
    @@ Diagnostic.createf Error ~code:Asset_not_found "%s: %s"
         (Unix.error_message e) m

let install ~(config : Config.t) ~source_path ~content =
  let open Result.Syntax in
  let* normalized = normalize source_path in
  match Hashtbl.find_opt router normalized with
  | Some uri -> Ok uri
  | None -> (
    match
      Multihash_digestif.of_cstruct `Sha3_256 (Cstruct.of_string content)
    with
    | Error _ ->
      error
      @@ Diagnostic.createf Error ~code:Internal_error "Asset_router.install"
    | Ok hash ->
      let cid = Cid.v ~version:`Cidv1 ~codec:`Raw ~base:`Base32 ~hash in
      let cid_str = Cid.to_string cid in
      let ext = Filename.extension normalized in
      let uri = URI.named_uri ~base:config.url (cid_str ^ ext) in
      Hashtbl.add router normalized uri;
      ok uri)

let uri_of_asset ?range ~source_path () =
  let open Result.Syntax in
  let* normalized = normalize ?range source_path in
  match Hashtbl.find_opt router normalized with
  | Some uri -> ok uri
  | None ->
    let () = failwith "todo: pass loc" in
    error @@ Diagnostic.createf Error ~code:Asset_has_no_content_address ""
