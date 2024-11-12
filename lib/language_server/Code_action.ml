(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_prelude

module State = Analysis.State
module L = Lsp.Types

let rec random_not_in keys =
  let attempt = Random.int (36 * 36 * 36 * 36 - 1) in
  if List.fold_left (fun x y -> x || y) false (List.map (fun k -> k = attempt) keys) then
    random_not_in keys
  else
    attempt

(*HACK: copied from Forester.ml. Find a good place for it.*)
let split_addr addr =
  (* primitively check for address of form YYYY-MM-DD *)
  let date_regex = Str.regexp {|^[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]$|} in
  if Str.string_match date_regex addr 0 then
    (addr, None)
  else
    match String.rindex_opt addr '-' with
    | Some i ->
      let prefix = String.sub addr 0 i
      and suffix = String.sub addr (i + 1) (String.length addr - i - 1)
      in
      begin
        match Forester_prelude.BaseN.Base36.int_of_string suffix with
        | Some key -> prefix, Some key
        | None -> addr, None
      end
    | _ -> addr, None

let next_addr ~prefix ~mode (addrs : (string * Lsp.Uri.t) List.t) =
  let keys =
    let@ (addr, uri) = List.filter_map @~ addrs in
    let prefix', key = split_addr addr in
    if prefix = prefix' then Option.map (fun key -> (key, uri)) key else None
  in
  let next, uri =
    match mode with
    | `Sequential ->
      let max, uri =
        List.fold_left
          (fun (i, uri) (acc_i, _) -> (max i acc_i, uri))
          (0, Lsp.Uri.of_path "")
          keys
      in
      1 + max, uri
    | `Random ->
      random_not_in (List.map fst keys),
      snd @@ List.find (Fun.const true) keys
  in
  let dest_dir =
    Lsp.Uri.to_path uri
    |> String.split_on_char '/'
    |> List.rev
    |> List.tl
    |> List.rev
    |> String.concat "/"
  in
  prefix ^ "-" ^ BaseN.Base36.string_of_int next, dest_dir

let resolve (params : L.CodeAction.t) =
  let server = State.get () in
  match params.kind with
  | Some (Other "new tree") ->
    let mode = `Sequential in
    let prefix =
      match params.data with
      | Some (`Assoc ["prefix", `String pfx]) -> pfx
      | _ -> ""
    in
    let addr, dest_dir =
      server.parsed
      |> Analysis.to_table
      |> Hashtbl.to_seq_keys
      |> Seq.filter_map
        (
          fun uri ->
            let Iri.(Absolute path | Relative path) =
              uri
              |> Util.uri_to_iri ~host: server.config.host
              |> Iri.path
            in
            match List.rev path with
            | name :: _ ->
              Some (name, uri)
            | _ -> None
        )
      |> List.of_seq
      |> next_addr ~prefix ~mode
    in
    let edit =
      let uri = Format.asprintf "%s/%s.tree" dest_dir addr |> Lsp.Uri.of_path in
      Some
        (
          L.WorkspaceEdit.create
            ~documentChanges: [`CreateFile (L.CreateFile.create ~uri ())]
            ()
        )
    in
    { params with edit }
  | _ -> params

let compute (_params : L.CodeActionParams.t) : L.CodeActionResult.t =
  let prefixes = ["foo"] in
  let actions =
    List.concat_map
      (
        fun pfx ->
          let sequential =
            L.CodeAction.create
              ~title: (Format.asprintf "create tree with prefix %s" pfx)
              ~kind: (L.CodeActionKind.Other "new tree")
              ~command: (L.Command.create ~command: "" ~title: "" ())
              ~data: (`Assoc ["prefix", `String pfx])
              ()
          in
          let random =
            L.CodeAction.create
              ~title: (Format.asprintf "create tree with prefix %s (random)" pfx)
              ~kind: (L.CodeActionKind.Other "new tree")
              ~command: (L.Command.create ~command: "" ~title: "" ())
              ~data: (`Assoc ["prefix", `String pfx])
              ()
          in
          [`CodeAction sequential; `CodeAction random]
      )
      prefixes
  in
  Some actions
