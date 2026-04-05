(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Eio
open Forester_core

module IO_error = struct
  type t =
    | Path_is_not_a_directory of string
    | Path_is_not_a_file of string
    | IO_error of string
    | Failed_to_create_directory of string
    | Failed_to_create_file of string
    | File_already_exists of string
  [@@deriving show]
end
open IO_error

let log a =
  Format.printf "%a@."
    Grace_ansi_renderer.(pp_diagnostic ?config:None ?code_to_string:None)
    a

let path_of_dir ~env dir =
  try
    let path = Path.(Stdenv.fs env / Unix.realpath dir) in
    assert (Path.is_directory path);
    Ok path
  with
  | Unix.Unix_error (e, _, m) ->
    error @@ IO_error (Format.asprintf "%s: %s" (Unix.error_message e) m)
  | Assert_failure (_, _, _) -> error @@ Path_is_not_a_directory dir

let path_of_file ~env file =
  try
    let path = Path.(Eio.Stdenv.fs env / Unix.realpath file) in
    assert (Path.is_file path);
    Ok path
  with
  | Unix.Unix_error (e, _, m) ->
    error @@ IO_error (Format.asprintf "%s: %s" (Unix.error_message e) m)
  | Assert_failure (_, _, _) -> error @@ Path_is_not_a_directory file

let paths_of_dirs ~env =
  List.partition_map
    ( path_of_dir ~env >>> function
      | Ok path -> right path
      | Error err -> left err )

let paths_of_files ~env =
  List.partition_map
    ( path_of_file ~env >>> function
      | Ok path -> right path
      | Error err -> left err )

module NullSink : Flow.Pi.SINK with type t = unit = struct
  type t = unit

  let single_write _ _ = 0
  let copy _ ~src:_ = ()
end

let null_sink () : Flow.sink_ty Resource.t =
  let ops = Eio.Flow.Pi.sink (module NullSink) in
  Eio.Resource.T ((), ops)

let ensure_context_of_path ~perm (path : _ Path.t) =
  let@ path', _ = Option.iter @~ Path.split path in
  Path.mkdirs ~exists_ok:true ~perm path'

let ensure_remove_file path =
  try Eio.Path.unlink path
  with Eio.Exn.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> ()

let with_open_tmp_dir ~env kont =
  let dir_name = string_of_int @@ Oo.id (object end) in
  let cwd = Eio.Stdenv.cwd env in
  let tmp = "_tmp" in
  let tmp_path = Eio.Path.(cwd / tmp / dir_name) in
  Path.mkdirs ~exists_ok:true ~perm:0o755 tmp_path;
  let@ p = Eio.Path.with_open_dir tmp_path in
  let result = kont p in
  Path.rmtree ~missing_ok:true tmp_path;
  result

let run_process ?(quiet = false) ~env ~cwd cmd =
  let mgr = Eio.Stdenv.process_mgr env in
  let outbuf = Buffer.create 100 in
  let errbuf = Buffer.create 100 in
  let errsink = Eio.Flow.buffer_sink errbuf in
  let outsink = Eio.Flow.buffer_sink outbuf in
  if not quiet then Eio.traceln "Running %s" (String.concat " " cmd);
  try Eio.Process.run ~cwd ~stdout:outsink ~stderr:errsink mgr cmd
  with exn ->
    Eio.traceln "Error: %s" (Buffer.contents errbuf);
    Eio.traceln "Output: %s" (Buffer.contents outbuf);
    raise exn

let file_exists path =
  try
    let@ _ = Eio.Path.with_open_in path in
    true
  with Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> false

let try_create_dir ~cwd dname =
  let ( / ) = Path.( / ) in
  if Eio.Path.is_directory (cwd / dname) then error @@ File_already_exists dname
  else
    try
      let () = Eio.Path.mkdir ~perm:0o755 (cwd / dname) in
      log @@ Diagnostic.createf Note "Created directory %s" dname;
      ok ()
    with _exn -> error @@ Failed_to_create_directory dname

let try_create_file ~cwd ?(content = "") fname =
  let ( / ) = Path.( / ) in
  if Eio.Path.is_file (cwd / fname) then error @@ File_already_exists fname
  else
    try
      let () = Eio.Path.save ~create:(`Exclusive 0o644) (cwd / fname) content in
      log @@ Diagnostic.createf Note "Created file %s" fname;
      ok ()
    with _exn -> error @@ Failed_to_create_file fname

(* TODO: test this! *)
let copy_to_dir ~env ~cwd ~source ~dest_dir =
  let path = Path.(cwd / dest_dir) in
  Path.mkdirs ~exists_ok:true ~perm:0o755 path;
  if Sys.unix then
    run_process ~quiet:true ~env ~cwd ["cp"; "-R"; source; dest_dir]
  else run_process ~quiet:true ~env ~cwd ["xcopy"; source; dest_dir ^ "/"]
