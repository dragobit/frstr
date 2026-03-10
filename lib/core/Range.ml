(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

include Grace.Range

type t = Grace.Range.t

type 'a located = {value: 'a; range: Grace.Range.t option}

let unloc a = {value = a; range = None}
let get_value {value; _} = value

let pp_located pp_arg fmt (x : 'a located) = pp_arg fmt x.value
let map : type a b. (a -> b) -> a located -> b located =
 fun f node -> {node with value = f node.value}

let located_t a = Repr.map a unloc get_value
let locate_lex ?source (start, end_) a =
  {range = Some (of_lex ?source (start, end_)); value = a}

let locate_opt range value = {range; value}
