(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core

type parse_error = {range: Grace.Range.t; msg: string} [@@deriving show]

val parse : Grace.Source.t -> Lexing.lexbuf -> (Code.t, parse_error) Result.t

val parse_document :
  config:Config.t -> Lsp.Text_document.t -> (Tree.code, parse_error) result

val parse_file : string -> (Code.t, parse_error) result
