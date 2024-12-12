(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core

val parse :
  ?stop_on_err: bool ->
  source: [`File of string | `String of Range.string_source] ->
  Lexing.lexbuf ->
  (Code.t, Reporter.diagnostic) result

val parse_file : string -> (Code.t, Reporter.diagnostic) result

val parse_document : Lsp.Text_document.t -> (Code.t, Reporter.diagnostic) result

(* val parse_string : *)
(*   source: [`File of string | `String of Range.string_source] -> *)
(*   string -> *)
(*   (Code.t, Reporter.diagnostic) result *)

(* val parse_from : *)
(*   source: [`File of string | `String of Range.string_source] -> *)
(*   [< `Eio_path of [> Eio.Fs.dir_ty] Eio.Path.t | `String of string] -> *)
(*   (Code.t, Reporter.diagnostic) result *)
