(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Std_open

let optional opt kont = match opt with None -> H.null [] | Some v -> kont v
let optional_ opt kont = match opt with None -> H.null_ | Some v -> kont v

let conditional test kont = if test then kont else H.null []
let conditional_ test kont = if test then kont else H.null_
