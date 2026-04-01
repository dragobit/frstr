(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

module T := Forester_core.Types
module P := Pure_html
module X := Forester_compiler.Xml_forester
module H := P.HTML
module Hx := P.Hx

type env = {
  forest: Forester_compiler.State.t;
  scope: Forester_core.URI.t option;
  loops: Loop_detection.t;
  xmlns: Forester_xml_names.Xmlns.t;
  in_backmatter: bool;
  mode: Forester_core.mode;
}

val default_env : forest:Forester_compiler.State.t -> env
val dynamic_env : forest:Forester_compiler.State.t -> env

val render_content : env:env -> T.content -> P.node list

val render_article_as_div :
  forest:Forester_compiler.State.t -> T.content T.article -> P.node

val render_page :
  forest:Forester_compiler.State.t ->
  ?mode:Forester_core.mode ->
  T.content T.article ->
  P.node * Forester_compiler.Error.t list

val html_redirect : path:string -> Pure_html.node

val render_article : env:env -> T.content T.article -> P.node

val render_section : env:env -> T.content T.section -> P.node
