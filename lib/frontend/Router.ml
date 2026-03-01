(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Routes

(* Static content that should always be available *)
type static =
  | Js_bundle
  | Favicon
  | Search_menu
  | Htmx
  | Stylesheet
  | Font of string
  | KaTeX_style
  | KaTeX_bundle

type route =
  | Static of static
  | Index
  | Tree of string
  | Foreign_tree of string
  | Home
  | Search
  | Query
  | Config
  | Json_manifest

let index () = nil
let font () = s "fonts" / str /? nil
let stylesheet () = s "style.css" /? nil
let js_bundle () = s "min.js" /? nil
let favicon () = s "favicon.ico" /? nil
let htmx () = s "htmx.js" /? nil
let config () = s "config" /? nil
let trees () = s "trees" / str /? nil
let foreign_trees () = s "trees" / s "foreign" / str /? nil
let search () = s "search" /? nil
let searchmenu () = s "searchmenu" /? nil
let home () = s "home" /? nil
let query () = s "query" /? nil
let json () = s "forest.json" /? nil
let katex_style () = s "katex.min.css" /? nil
let katex_bundle () = s "katex.min.js" /? nil

let routes : route router =
  one_of
    [
      index () @--> Index;
      (font () @--> fun s -> Static (Font s));
      stylesheet () @--> Static Stylesheet;
      js_bundle () @--> Static Js_bundle;
      favicon () @--> Static Favicon;
      htmx () @--> Static Htmx;
      config () @--> Config;
      (trees () @--> fun s -> Tree s);
      (foreign_trees () @--> fun s -> Tree s);
      search () @--> Search;
      searchmenu () @--> Static Search_menu;
      home () @--> Home;
      query () @--> Query;
      json () @--> Json_manifest;
      katex_style () @--> Static KaTeX_style;
      katex_bundle () @--> Static KaTeX_bundle;
    ]
