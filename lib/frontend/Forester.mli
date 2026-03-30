(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_compiler
open Forester_core

type env = Eio_unix.Stdenv.base
type dir = Eio.Fs.dir_ty Eio.Path.t
type target = HTML | JSON | XML | STRING

val render_forest : dev:bool -> emit_legacy_xml:bool -> forest:State.t -> unit
val copy_contents_of_dir : env:env -> forest:State.t -> dir -> unit

val create_tree :
  env:env ->
  dest_dir:string option ->
  prefix:string option ->
  template:string option ->
  mode:[`Sequential | `Random] ->
  forest:State.t ->
  (string, 'a Diagnostic.t) result

val json_manifest : dev:bool -> forest:State.t -> string
val complete : forest:State.t -> string -> (string * string) List.t

val outputs_for_json_blob_syndication :
  forest:State.t ->
  Types.(content json_blob_syndication) ->
  (URI.t * string) list

val get_sorted_articles :
  forest:State.t -> Vertex_set.t -> Types.(content article) list
