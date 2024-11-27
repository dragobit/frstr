(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_core
open Forester_compiler
open Forester_frontend

module L = Lsp.Types
(* module F = Analysis.F *)
(* module PT = Analysis.PT *)

let (let*) = Option.bind

(* TODO: handle external links as well? *)
let compute (params : L.DocumentLinkParams.t) =
  let server = State.get () in
  let host = server.config.host in
  let module F = (val server.forest) in
  let module PT = Forester_forest.Plain_text_client.Make(F)(Forester_forest.Plain_text_client.Default_params) in
  match params with
  | { textDocument; _ } ->
    let server = State.get () in
    (* TODO: Don't recompute resolver every time*)
    let resolver = Compiler.make_resolver server.documents in
    let links =
      match Compiler.resolve ~host textDocument.uri server.parsed with
      | Some tree ->
        begin
          tree.code
          |> List.filter_map
            (
              fun node ->
                match Range.(node.value) with
                | Code.Group (Squares, [{ value = Text addr; _ }])
                | Code.Group (Parens, [{ value = Text addr; _ }])
                | Code.Group (Braces, [{ value = Text addr; _ }]) ->
                  (* TODO: Need to analyse syn *)
                  let range = (Lsp_shims.Loc.lsp_range_of_range node.loc) in
                  let iri = (Iri_scheme.user_iri ~host: server.config.host addr) in
                  let* target = Hashtbl.find_opt resolver iri in
                  let* { frontmatter; _ } = F.get_article iri in
                  let* tooltip = Option.map PT.string_of_content frontmatter.title in
                  let link =
                    L.DocumentLink.create
                      ~range
                      ~target
                      ~tooltip
                      ()
                  in
                  Some link
                | _ ->
                  None
            )
        end
      | None ->
        []
    in
    Some links
