(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Combinators
open Forester_core

open struct
  module P = Pure_html
  module H = Pure_html.HTML
end

let page_header ~is_home ~dev =
  let open H in
  header
    [class_ "header"]
    [
      nav
        [class_ "nav"]
        [
          conditional (not is_home)
            (div
               [class_ "logo"]
               [a [href "/index/index.html"; title_ "home"] [P.txt "« Home"]]);
          conditional dev (div [class_ "nav-right"] [Doc_button.v]);
        ];
    ]

let v ~dev ?(is_home = false) ?(title_string = "") ?(source_path = None)
    ?(render_header = false) ~mode c =
  let open H in
  html []
    [
      head []
        [
          meta [http_equiv `content_type; content "text/html"; charset "UTF-8"];
          meta
            [name "viewport"; content "width=device-width, initial-scale=1.0"];
          link [rel "stylesheet"; href "/style.css"];
          link [rel "stylesheet"; href "/katex.min.css"];
          (match mode with
          | Dynamic -> H.null [script [type_ "module"; src "/htmx.js"] ""]
          | Static -> H.null []);
          (if dev then
             optional source_path (fun path ->
                 script [type_ "module"] "window.sourcePath = '%s'" path)
           else H.null []);
          script [type_ "module"; src "/min.js"] "";
          title [] "%s" title_string;
        ];
      body []
        [
          P.std_tag "ninja-keys"
            [placeholder "Start typing a note title or ID"]
            [];
          conditional render_header (page_header ~is_home ~dev);
          div [id "grid-wrapper"] c;
        ];
    ]
