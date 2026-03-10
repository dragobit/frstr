(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

(** Various utility functions.*)

include Fun_util
include Bwd
module String_util = String_util
module Option_util = Option_util
module List_util = List_util
module BaseN = BaseN
module Compare = Compare

(*
module Seq = struct
  include Seq

  let error_partition : ('a -> ('b, 'c) Result.t) -> 'a t -> 'b t * 'c t =
   fun f results -> partition_map (f >>> Either.of_result) results

  let partition_fold_error f xs = error_partition f xs |> Pair.map_snd concat
end
*)

let error e = Error e
let ok e = Ok e

let right = Either.right
let left = Either.left

module Message = Message
module Diagnostic = Grace.Diagnostic

type message = Message.t
type error = Message.t Grace.Diagnostic.t
type 'a res = ('a, error) Result.t
