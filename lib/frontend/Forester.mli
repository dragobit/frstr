(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Forester_forest

type env = Eio_unix.Stdenv.base
type dir = Eio.Fs.dir_ty Eio.Path.t

type format = HTML | JSON | XML | STRING

val plant_assets :
  env:
  < cwd: [> Eio.Fs.dir_ty] Eio.Path.t;
  fs: Eio.Fs.dir_ty Eio.Path.t;
  .. > ->
  host: string ->
  asset_dirs: Eio.Fs.dir_ty Eio.Path.t list ->
  forest: State.t ->
  unit

val plant_raw_forest_from_dirs :
  env: env ->
  dev: bool ->
  config: Forester_forest.Config.Forest_config.t ->
  State.t

val render_forest :
  dev: bool ->
  forest: State.t ->
  unit

val render_tree :
  env: env ->
  format: format ->
  config: Forester_forest.Config.Forest_config.t ->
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
  forest: State.t ->
  string

(* val export_publication : *)
(*   env:< cwd : [> Eio.Fs.dir_ty ] Eio.Path.t; .. > -> Forester_compiler.Job.publication -> unit *)

val json_manifest :
  dev: bool ->
  forest: State.t ->
  string

val complete :
  forest: State.t ->
  string ->
  (iri * string) Seq.t
