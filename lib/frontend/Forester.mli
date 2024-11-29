(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core

type env = Eio_unix.Stdenv.base
type dir = Eio.Fs.dir_ty Eio.Path.t

type format = JSON | HTML | XML

val parse_trees_in_dirs :
  dev: bool ->
  ?ignore_malformed: bool ->
  Eio.Fs.dir_ty Eio.Path.t list ->
  Forester_compiler.Code.tree list

val plant_assets :
  env:
  < cwd: [> Eio.Fs.dir_ty] Eio.Path.t;
  fs: Eio.Fs.dir_ty Eio.Path.t;
  .. > ->
  host: string ->
  asset_dirs: Eio.Fs.dir_ty Eio.Path.t list ->
  unit

val plant_raw_forest_from_dirs :
  env: env ->
  config: Forester_forest.Config.Forest_config.t ->
  Compiler.state

val render_forest :
  dev: bool ->
  forest: Compiler.state ->
  unit

val render_tree :
  env: env ->
  format: format ->
  Compiler.state ->
  string ->
  unit

val copy_contents_of_dir :
  env: env ->
  dir ->
  unit

val create_tree :
  env: env ->
  prefix: string ->
  template: string option ->
  mode: [`Sequential | `Random] ->
  config: Forester_forest.Config.Forest_config.t ->
  string

(* val export_publication : *)
(*   env:< cwd : [> Eio.Fs.dir_ty ] Eio.Path.t; .. > -> Forester_compiler.Job.publication -> unit *)

val json_manifest :
  dev: bool ->
  forest: Compiler.state ->
  string

val complete :
  host: string ->
  string ->
  (iri * string) Seq.t
