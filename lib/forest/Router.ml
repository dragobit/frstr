(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_prelude
open Forester_core
open Forester_compiler

type t =
  | Fs of (iri, Eio.Fs.dir_ty Eio.Path.t) Hashtbl.t
  | Text_document of (iri, Lsp.Text_document.t) Hashtbl.t
  | Tree of (iri, Code.tree) Hashtbl.t

let parse_document d =
  let source_path = Lsp.Text_document.documentUri d |> Lsp.Uri.to_path in
  if source_path = "" then assert false;
  match Parse.parse_string
    ~source: (`File source_path)
    (Lsp.Text_document.text d) with
  | Error _ -> None
  | Ok code ->
    let addr =
      Some
        (
          try
            source_path
            |> Filename.basename
            |> Filename.chop_extension
          with
            | _ -> Eio.traceln "failed to parse document"; exit 1
        )
    in
    Some Code.({ code; source_path = Some source_path; addr })

let parse_path path =
  match Parse.parse_from (`Eio_path path) with
  | Error _ -> None
  | Ok code ->
    let@ _, basename = Option.bind @@ Eio.Path.split path in
    let source_path = path |> Eio.Path.native_exn |> Unix.realpath |> Option.some in
    let addr =
      try
        Some (Filename.chop_extension basename)
      with
        | _ -> Eio.traceln "failed to parse path"; exit 1
    in
    Some Code.({ code; source_path; addr })

let resolve_tree ~host dep resolver : Code.tree option =
  let iri = Iri_scheme.user_iri ~host dep in
  match resolver with
  | Fs tbl ->
    begin
      match Hashtbl.find_opt tbl iri with
      | None -> None
      | Some path -> parse_path path
    end
  | Text_document tbl ->
    begin
      match Hashtbl.find_opt tbl iri with
      | None -> None
      | Some d -> parse_document d
    end
  | Tree tbl -> Hashtbl.find_opt tbl iri

let resolve_iri
    : t -> iri -> string option
  = fun resolver iri ->
    match resolver with
    | Fs tbl ->
      begin
        match Hashtbl.find_opt tbl iri with
        | None -> None
        | Some path -> Some (Eio.Path.native_exn path)
      end
    | Text_document tbl ->
      begin
        match Hashtbl.find_opt tbl iri with
        | None -> None
        | Some doc ->
          doc
          |> Lsp.Text_document.documentUri
          |> Lsp.Uri.to_path
          |> Option.some
      end
    | Tree tbl ->
      begin
        match Hashtbl.find_opt tbl iri with
        | None -> None
        | Some { source_path; addr; code } -> source_path
      end

let resolve_tree
    : t -> iri -> Code.tree option
  = fun resolver iri ->
    match resolver with
    | Tree _ -> None
    | Text_document _ -> None
    | Fs tbl ->
      match Hashtbl.find_opt tbl iri with
      | None -> None
      | Some path ->
        match Parse.parse_from (`Eio_path path) with
        | Error _ ->
          None
        | Ok code ->
          let@ _, basename = Option.bind @@ Eio.Path.split path in
          let source_path = path |> Eio.Path.native_exn |> Unix.realpath |> Option.some in
          let addr =
            try
              Some (Filename.chop_extension basename)
            with
              | _ -> Eio.traceln "failed to parse resolve tree"; exit 1
          in
          Some Code.{ code; source_path; addr }

let of_tree_dirs ~host tree_dirs : t =
  Fs
    (
      tree_dirs
      |> Forest_scanner.scan_directories
      |> Seq.map
        (
          fun path ->
            let iri =
              path
              |> Eio.Path.native_exn
              |> Unix.realpath
              |> Iri_util.path_to_iri ~host
            in
            (iri, path)
        )
      |> Hashtbl.of_seq
    )
