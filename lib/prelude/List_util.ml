(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)
open Fun_util

let rec prepend_to_all sep = function
  | [] -> []
  | x :: xs -> sep :: x :: prepend_to_all sep xs

let intersperse sep = function
  | [] -> []
  | x :: xs -> x :: prepend_to_all sep xs

let either_of_result = function Ok v -> Either.Right v | Error err -> Left err

let error_partition : type a b err.
    (a -> (b, err) Result.t) -> a list -> err list * b list =
 fun f -> List.partition_map (f >>> either_of_result)

let partition_fold_error :
    ('a -> ('b list, 'c list) result) -> 'a list -> 'b list * 'b list =
 fun f xs -> error_partition f xs |> Pair.map_snd List.concat

let rec prepend_to_all sep = function
  | [] -> []
  | x :: xs -> sep :: x :: prepend_to_all sep xs

let intersperse sep = function
  | [] -> []
  | x :: xs -> x :: prepend_to_all sep xs
