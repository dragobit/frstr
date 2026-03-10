(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_core

let suggestions ?prefix ~(limit : int) (p : Trie.bwd_path) :
    ('data, 'tag) Trie.t -> ('data, int) Trie.t =
  let compare p d =
    String.edit_distance ~limit
      (String.concat "" (Bwd.to_list p))
      (String.concat "" (Bwd.to_list d))
  in
  Trie.filter_map ?prefix @@ fun q (data, _) ->
  let i = compare p q in
  if i > limit then None else Some (data, i)

let suggestions ~visible path =
  suggestions ~limit:2 (Bwd.of_list path) visible
  |> Trie.to_seq
  |> Seq.map (fun (path, (data, distance)) -> (path, data, distance))
  |> List.of_seq
  |> List.sort (fun (_, _, a) (_, _, b) -> Int.compare a b)

let create_suggestions ~visible path : Diagnostic.Message.t list =
  let suggestions = suggestions ~visible path in
  let extra_remarks =
    if List.length suggestions > 0 then
      let path, data, _ = List.hd suggestions in
      let location_hint =
        match data with
        | Syn.Term ({range = Some range; _} :: _) -> begin
          match Range.source range with
          | `File name | `Reader {name = Some name; _} ->
            [Diagnostic.Message.createf "defined in %s" name]
          | _ -> []
        end
        | _ -> []
      in
      [Diagnostic.Message.createf "Did you mean %a?" Trie.pp_path path]
      @ location_hint
    else []
  in
  extra_remarks
