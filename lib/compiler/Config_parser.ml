(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Config_error
open Result.Syntax

let pp_dirlist fmt key =
  Format.(
    fprintf fmt "[%a]"
      (pp_print_list ~pp_sep:(fun fmt () -> fprintf fmt "; ") pp_print_string)
      key)

(** In order to warn the user about unrecognized configuration options, we
    construct the set of keys and remove them when they are read. *)
module Key_set = struct
  include Set.Make (struct
    type t = Toml.Types.Table.key list

    let compare = compare
  end)

  let remove : string list -> t -> t =
   fun strs set ->
    let key = List.map Toml.Types.Table.Key.of_string strs in
    remove key set
end

let keys (tbl : Toml.Types.value Toml.Types.Table.t) =
  let rec go current keys tbl =
    List.fold_left
      begin fun acc (key, value) ->
        match value with
        | Toml.Types.TBool _ | TInt _ | TFloat _ | TString _ | TDate _
        | TArray _ ->
          (key :: current) :: acc
        | TTable tbl -> go (key :: current) acc tbl
      end
      keys
      (Toml.Types.Table.to_list tbl)
  in
  Key_set.of_list @@ List.map List.rev @@ go [] [] tbl

let parse lexbuf filename : (Config.t, _ Config_error.t) result =
  match Toml.Parser.parse lexbuf filename with
  | `Error (msg, {source; _}) ->
    let range = Grace.Range.of_lexbuf ~source:(`File source) lexbuf in
    error @@ Config_error.Parse_error {range; msg}
  | `Ok tbl ->
    let open Toml.Lenses in
    let keys = ref (keys tbl) in
    let with_default ~value ~pp_value k lens =
      let open Toml.Lenses in
      match get tbl lens with
      | None ->
        Format.printf "%a@."
          Grace_ansi_renderer.(pp_diagnostic ?config:None ?code_to_string:None)
          Diagnostic.(
            createf Warning "option [%a] not set, using default %a"
              Format.(
                pp_print_list
                  ~pp_sep:(fun fmt () -> fprintf fmt ".")
                  pp_print_string)
              k pp_value value);

        value
      | Some v ->
        keys := Key_set.remove k !keys;
        v
    in
    let forest = key "forest" |-- table in
    let* url =
      let k = ["forest"; "url"] in
      match get tbl (forest |-- key "url" |-- string) with
      | Some url ->
        keys := Key_set.remove k !keys;
        begin try ok @@ URI.of_string_exn url
        with _ -> error @@ Invalid_url url
        (*
          @@ Diagnostic.createf Error ~code:Configuration_error
               "Invalid URL specified in `url` key."
               *)
        end
      | None -> ok Config.default_url
    in
    let default = Config.default ~url () in
    let trees =
      let k = ["forest"; "trees"] in
      with_default ~value:default.trees ~pp_value:pp_dirlist k
        (forest |-- key "trees" |-- array |-- strings)
    in
    let errors, foreign =
      let k = ["forest"; "foreign"] in
      match get tbl (forest |-- key "foreign" |-- array |-- tables) with
      | None -> ([], default.foreign)
      | Some foreign_tbls -> (
        keys := Key_set.remove k !keys;
        let@ foreign_tbl = List_util.error_partition @~ foreign_tbls in
        let route_locally =
          match get foreign_tbl (key "route_locally" |-- bool) with
          | None -> true
          | Some b -> b
        in
        let include_in_manifest =
          match get foreign_tbl (key "include_in_manifest" |-- bool) with
          | None -> true
          | Some b -> b
        in
        match get foreign_tbl (key "path" |-- string) with
        | None -> error @@ No_path_in_foreign_table
        | Some path -> ok Config.{path; route_locally; include_in_manifest})
    in
    let assets =
      with_default ~value:default.assets ~pp_value:pp_dirlist
        ["forest"; "assets"]
        (forest |-- key "assets" |-- array |-- strings)
    in
    let home =
      let k = ["forest"; "home"] in
      URI.named_uri ~base:url
      @@ with_default ~value:"index" ~pp_value:Format.pp_print_string k
           (forest |-- key "home" |-- string)
    in
    let theme = get tbl (forest |-- key "theme" |-- string) in
    (if not (Key_set.is_empty !keys) then
       let unused_keys =
         !keys |> Key_set.to_list
         |> List.map
              (List.map Toml.Types.Table.Key.to_string >>> String.concat ".")
       in
       Error.(print @@ of_config_error @@ Unknown_options unused_keys));
    List.iter Error.(of_config_error >>> print) errors;
    ok @@ Config.{url; assets; trees; foreign; home; theme}

let parse_forest_config_string str =
  let lexbuf = Lexing.from_string str in
  parse lexbuf "<anonymous>"

let validate ~env config =
  let is_dir path_str =
    try
      let path = Eio.(Path.(Stdenv.fs env / Unix.realpath path_str)) in
      assert (Eio.Path.is_directory path);
      ok ()
    with _ -> error @@ Missing_dir path_str
  in
  let is_file path_str =
    try
      let path = Eio.(Path.(Stdenv.fs env / Unix.realpath path_str)) in
      assert (Eio.Path.is_file path);
      ok ()
    with _ -> error @@ Missing_file path_str
  in
  let flip = function Error e -> Ok e | Ok v -> Error v in
  match config with
  | Config.{trees; assets; foreign; theme; _} ->
    let foreign_blobs = List.map (fun Config.{path; _} -> path) foreign in
    let r = List.filter_map (is_dir >>> flip >>> Result.to_option) trees in
    let s = List.filter_map (is_dir >>> flip >>> Result.to_option) assets in
    let t =
      List.filter_map (is_file >>> flip >>> Result.to_option) foreign_blobs
    in
    let u =
      match theme with
      | None -> []
      | Some dir -> ( match is_dir dir with Ok _ -> [] | Error e -> [e])
    in
    let errs = List.concat [r; s; t; u] in
    if List.is_empty @@ errs then ok config else error errs

let parse_forest_config_file ~env filename =
  let* ch =
    try ok @@ open_in filename
    with Sys_error _exn -> error @@ [Missing_file filename]
  in
  let@ () = Fun.protect ~finally:(fun _ -> close_in ch) in
  let lexbuf = Lexing.from_channel ch in
  let result = Result.map_error List.singleton @@ parse lexbuf filename in
  Sys.chdir @@ Filename.dirname filename;
  Result.bind result (validate ~env)
