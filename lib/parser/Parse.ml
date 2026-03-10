(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Lexing

open Grace

let buffer_lexer lexer =
  let buf = ref [] in
  let rec loop lexbuf =
    match !buf with
    | v :: vs ->
      buf := vs;
      v
    | [] -> (
      match lexer lexbuf with
      | v :: vs ->
        buf := vs @ !buf;
        v
      | [] -> loop lexbuf)
  in
  loop

let lexer =
  let@ lexbuf = buffer_lexer in
  match Stack.top @@ Lexer.mode_stack with
  | Main -> Lexer.token lexbuf
  | Ident_init -> Lexer.ident_init lexbuf
  | Ident_fragments -> Lexer.ident_fragments lexbuf
  | Verbatim (herald, buffer) -> Lexer.verbatim herald buffer lexbuf

let parse source lexbuf =
  let module Parser = Grammar.Make (struct
    let v = source
  end) in
  try ok @@ Parser.main lexer lexbuf
  with _ -> error @@ Diagnostic.createf Error ""
