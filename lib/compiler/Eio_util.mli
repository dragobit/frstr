(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

module IO_error : sig
  type t =
    | Path_is_not_a_directory of string
    | Path_is_not_a_file of string
    | IO_error of string
    | Failed_to_create_directory of string
    | Failed_to_create_file of string
    | File_already_exists of string
  [@@deriving show]
end

open Eio

val path_of_dir :
  env:< fs : ([> Fs.dir_ty] as 'a) Path.t ; .. > ->
  string ->
  ('a Path.t, IO_error.t) result

val path_of_file :
  env:< fs : ([> Fs.dir_ty] as 'a) Path.t ; .. > ->
  string ->
  ('a Path.t, IO_error.t) result

val paths_of_dirs :
  env:< fs : ([> Fs.dir_ty] as 'a) Path.t ; .. > ->
  string list ->
  IO_error.t list * 'a Path.t list

val paths_of_files :
  env:< fs : ([> Fs.dir_ty] as 'a) Path.t ; .. > ->
  string list ->
  IO_error.t list * 'a Path.t list

val null_sink : unit -> Flow.sink_ty Resource.t

val ensure_context_of_path : perm:int -> [> Fs.dir_ty] Path.t -> unit

val ensure_remove_file : [> Fs.dir_ty] Path.t -> unit

val with_open_tmp_dir :
  env:< cwd : [> Fs.dir_ty] Path.t ; .. > ->
  ([< `Close | `Dir > `Dir] Path.t -> 'a) ->
  'a

val run_process :
  ?quiet:bool ->
  env:< process_mgr : [> [> `Generic] Process.mgr_ty] Resource.t ; .. > ->
  cwd:[> Fs.dir_ty] Path.t ->
  string list ->
  unit

val file_exists : [> Fs.dir_ty] Path.t -> bool

val try_create_dir :
  cwd:[> Fs.dir_ty] Path.t -> string -> (unit, IO_error.t) result

val try_create_file :
  cwd:[> Fs.dir_ty] Path.t ->
  ?content:string ->
  string ->
  (unit, IO_error.t) result

val copy_to_dir :
  env:< process_mgr : [> [> `Generic] Process.mgr_ty] Resource.t ; .. > ->
  cwd:[> Fs.dir_ty] Path.t ->
  source:string ->
  dest_dir:string ->
  unit
