(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Message
open Result.Syntax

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

let pp_dirlist fmt key =
  Format.(
    fprintf fmt "[%a]"
      (pp_print_list ~pp_sep:(fun fmt () -> fprintf fmt "; ") pp_print_string)
      key)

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

let parse lexbuf filename : Config.t res =
  match Toml.Parser.parse lexbuf filename with
  | `Error (desc, {source; _}) ->
    let range = Range.of_lexbuf ~source:(`File source) lexbuf in
    error
    @@ Diagnostic.createf Error
         ~labels:[Error.empty_label ~range]
         ~code:Configuration_error "%s" desc
  | `Ok tbl ->
    let open Toml.Lenses in
    let keys = ref (keys tbl) in
    let with_default ~value ~pp_value k lens =
      let open Toml.Lenses in
      match get tbl lens with
      | None ->
        Error.print
        @@ Diagnostic.createf Warning "option [%a] not set, using default %a"
             Format.(
               pp_print_list
                 ~pp_sep:(fun fmt () -> fprintf fmt ".")
                 pp_print_string)
             k pp_value value;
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
        with _ ->
          error
          @@ Diagnostic.createf Error ~code:Configuration_error
               "Invalid URL specified in `url` key."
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
        | None ->
          error @@ Diagnostic.createf Error ~code:Required_config_option "path"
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
       Error.print
       @@ Diagnostic.createf Warning
            "These configuration options are unknown: %a"
            Format.(
              pp_print_list
                ~pp_sep:(fun fmt () -> fprintf fmt "@.")
                pp_print_string)
            unused_keys);
    List.iter Error.print errors;
    ok @@ Config.{url; assets; trees; foreign; home; theme}

let parse_forest_config_string str =
  let lexbuf = Lexing.from_string str in
  parse lexbuf "<anonymous>"

let parse_forest_config_file filename =
  try
    let ch = open_in filename in
    let@ () = Fun.protect ~finally:(fun _ -> close_in ch) in
    let lexbuf = Lexing.from_channel ch in
    let result = parse lexbuf filename in
    Sys.chdir @@ Filename.dirname filename;
    result
  with Sys_error exn ->
    error @@ Diagnostic.createf Error ~code:IO_error "%s" exn
