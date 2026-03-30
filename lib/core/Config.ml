(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

type foreign = {path: string; route_locally: bool; include_in_manifest: bool}
[@@deriving show, repr]

type t = {
  trees: string list;
  assets: string list;
  foreign: foreign list;
  url: URI.t;
  home: URI.t;
  theme: string option;
}
[@@deriving show, repr]

let default_url = URI.of_string_exn "http://forest.local/"
let docs_url = URI.of_string_exn "http://docs"

let default ?(url = default_url) () : t =
  {
    trees = ["trees"];
    assets = [];
    foreign = [];
    url;
    home = URI.named_uri ~base:url "index";
    theme = None;
  }

let home_uri config = config.home

type error = Missing_directory of string
