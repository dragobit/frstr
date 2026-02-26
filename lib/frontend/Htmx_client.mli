(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Forester_compiler
module T := Types
module Env := Html_client.Env

val render_article : forest:State.t -> T.content T.article -> Pure_html.node
val render_content : env:Env.t -> T.content -> Pure_html.node list
val render_toc_mainmatter : T.content -> Pure_html.node
val render_query_result :
  forest:State.t -> Forester_core.Vertex_set.t -> Pure_html.node
