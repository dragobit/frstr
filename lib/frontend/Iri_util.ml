(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_prelude

let rec random_not_in keys =
  let attempt = Random.int (36 * 36 * 36 * 36 - 1) in
  if List.fold_left (fun x y -> x || y) false (List.map (fun k -> k = attempt) keys) then
    random_not_in keys
  else
    attempt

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
        match BaseN.Base36.int_of_string suffix with
        | Some key -> prefix, Some key
        | None -> addr, None
      end
    | _ -> addr, None

let next_addr
    ~prefix
    ~mode
    ~(config : Config.Forest_config.t)
    (addrs : (string * string) List.t)
  =
  let keys =
    let@ (addr, uri) = List.filter_map @~ addrs in
    let prefix', key = split_addr addr in
    if prefix = prefix' then
      Option.map (fun key -> (key, uri)) key
    else None
  in
  let next, dest_dir =
    match mode with
    | `Sequential ->
      let max, uri =
        List.fold_left
          (fun (i, uri) (acc_i, _) -> (max i acc_i, uri))
          (0, List.hd config.trees)
          keys
      in
      1 + max, uri
    | `Random ->
      random_not_in (List.map fst keys),
      snd @@ List.hd keys
  in
  prefix ^ "-" ^ BaseN.Base36.string_of_int next, dest_dir
