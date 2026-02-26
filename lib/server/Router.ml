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

type route = Static of static | Index | Tree of string | Home | Search | Query

let routes : route router =
  one_of
    [
      route Routes.nil Index;
      route (s "fonts" / str /? nil) (fun s -> Static (Font s));
      route (s "style.css" /? nil) (Static Stylesheet);
      route (s "min.js" /? nil) (Static Js_bundle);
      route (s "favicon.ico" /? nil) (Static Favicon);
      route (s "trees" / str /? nil) (fun s -> Tree s);
      route (s "search" /? nil) Search;
      route (s "searchmenu" /? nil) (Static Search_menu);
      route (s "home" /? nil) Home;
      route (s "htmx.js" /? nil) (Static Htmx);
    ]
