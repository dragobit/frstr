(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)
open Forester_prelude
open Grace

include Range

type t = Range.t

let total ~source =
  let eos_index = Byte_index.of_int @@ Source.length source in
  create ~source Byte_index.initial eos_index

let t =
  let module T = struct
    let byte_index =
      Repr.(map int Byte_index.of_int Byte_index.(to_string >>> int_of_string))

    type string_source = Source.string_source = {
      name: string option;
      content: string;
    }
    [@@deriving repr]

    let reader =
      Repr.(
        map int
          (fun id ->
            Source.Reader.
              {id; name = None; length = 0; unsafe_get = Fun.const ' '})
          (fun {id; _} -> id))

    type source =
      [ `File of string
      | `String of string_source
      | `Reader of (Source.Reader.t[@repr reader]) ]
    [@@deriving repr]

    type range = {
      start: (Byte_index.t[@repr byte_index]);
      stop: (Byte_index.t[@repr byte_index]);
      source: (Source.t[@repr source_t]);
    }
    [@@deriving repr]

    let of_range {source; start; stop} = Range.create ~source start stop
    let to_range range =
      let open Range in
      let source = source range in
      let start = start range in
      let stop = stop range in
      {source; start; stop}
    let repr = Repr.map range_t of_range to_range
  end in
  T.repr

type 'a located_opt = {value: 'a; range: t option} [@@deriving show]
let get_value {value; _} = value

type 'a located = {value: 'a; range: t} [@@deriving repr, show]

let builtin_range =
  initial
    (`Reader {id = 0; length = 0; name = None; unsafe_get = (fun _ -> ' ')})

let builtin value = {range = builtin_range; value}

let unloc a : 'a located_opt = {value = a; range = None}

(*let pp_located pp_arg fmt (x : 'a located) = pp_arg fmt x.value*)
let map : type a b. (a -> b) -> a located -> b located =
 fun f node -> {node with value = f node.value}

let located_opt_t a = Repr.map a unloc get_value
let locate_lex ?source (start, end_) a : 'a located =
  {range = of_lex ?source (start, end_); value = a}

let locate_opt range value : _ located_opt = {range; value}
let locate range value : _ located = {range; value}

let merge_opt r s =
  match (r, s) with
  | None, None -> None
  | Some r, None -> Some r
  | None, Some s -> Some s
  | Some r, Some s -> Some (merge r s)

let foldf range =
  match range with
  | Some range -> [Diagnostic.Label.createf ~priority:Primary ~range ""]
  | None -> []
