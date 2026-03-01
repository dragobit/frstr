(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open struct
  module P = Pure_html
  module H = P.HTML
end

let v =
  let open H in
  a [href "/foreign/docs/index"; class_ "docs-button link local"] [P.txt "Docs"]
