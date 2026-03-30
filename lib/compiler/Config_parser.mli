(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core

val parse_forest_config_string : string -> (Config.t, 'a Config_error.t) result

val parse_forest_config_file :
  env:< fs : [> Eio.Fs.dir_ty] Eio.Path.t ; .. > ->
  string ->
  (Config.t, 'a Config_error.t list) result
