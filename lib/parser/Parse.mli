(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core

type error = {range: Grace.Range.t; msg: string} [@@deriving show]

val parse : Grace.Source.t -> Lexing.lexbuf -> (Code.t, error) Result.t

val parse_document : Lsp.Text_document.t -> (Code.t Tree.tree, error) result

val parse_file : string -> (Code.t, error) result
