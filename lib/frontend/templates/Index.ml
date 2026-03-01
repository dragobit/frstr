(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Pure_html
open HTML

let v =
  Page.v
    [
      article
        [
          id "tree-container";
          Hx.get "/home";
          Hx.trigger "load";
          Hx.target "this";
          Hx.swap "outerHTML";
        ]
        [];
    ]
