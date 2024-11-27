(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_core
open Forester_frontend

module L = Lsp.Types

let (let*) = Option.bind

let compute (params : L.InlayHintParams.t) : L.InlayHint.t list option =
  match params with
  | {
    textDocument;
    _;
  } ->
    let server = State.get () in
    let host = server.config.host in
    let module F = (val server.forest) in
    let module PT = Forester_forest.Plain_text_client.Make(F)(Forester_forest.Plain_text_client.Default_params) in
    match Compiler.resolve ~host textDocument.uri server.parsed with
    | None ->
      None
    | Some { code; _ } ->
      F.get_all_resources ()
      |> Seq.iter
        (
          fun resource ->
            match resource with
            | Types.Article { frontmatter; _ } ->
              Eio.traceln "%a" (Types.(pp_frontmatter pp_content)) frontmatter
            | Types.Asset _ -> ()
        );
      code
      |> Analysis.flatten
      |> List.filter_map
        (
          fun
              (Range.{ loc; _ } as node)
            ->
            match Option.map Range.view loc with
            | None -> None
            | Some (`End_of_file _) -> None
            | Some (`Range (_, pos)) ->
              match Analysis.extract_addr node with
              | None -> None
              | Some str ->
                (* Eio.traceln "got addr"; *)
                let iri = Iri_scheme.user_iri ~host: server.config.host str in
                match F.get_article iri with
                | None ->
                  (* Eio.traceln "article %a not found" pp_iri iri; *)
                  None
                | Some { frontmatter; _ } ->
                  (* Eio.traceln "got article"; *)
                  match frontmatter.title with
                  | None -> None
                  | Some title ->
                    (* Eio.traceln "got title"; *)
                    let content = " " ^ PT.string_of_content title in
                    (* Eio.traceln "made content title"; *)
                    Some
                      (
                        L.InlayHint.create
                          ~position: (Lsp_shims.Loc.lsp_pos_of_pos pos)
                          ~label: (`String content)
                          ()
                      )
        )
      |> Option.some
