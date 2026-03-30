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

let error e = Error e
let ok e = Ok e

let right = Either.right
let left = Either.left

module Diagnostic = Grace.Diagnostic
