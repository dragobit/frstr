(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core

type exit = Fail | Finished [@@deriving show]

type t =
  | Quit of exit
  | Build_import_graph
  | Plant_assets
  | Plant_foreign
  | Done
  | Load_configured_dirs
  | Parse_all
  | Expand_all
  | Eval_all
  | Render_all
  | Load_tree of (Eio.Fs.dir_ty Eio.Path.t[@printer Eio.Path.pp])
  | Parse of
      (Lsp.Uri.t
      [@printer fun fmt uri -> fprintf fmt "%s" (Lsp.Uri.to_string uri)])
  | Expand of URI.t
  | Eval of URI.t
  | Render of URI.t
  | Query of (string, Vertex.t) Datalog_expr.query
  | Query_results of (Vertex_set.t[@opaque])
  | Report_errors of ((Error.t[@opaque]) list * t)
  | Run_jobs of Job.job Range.located list
[@@deriving show]

let report ~errors ~and_then =
  if List.length errors > 0 then Report_errors (errors, and_then) else and_then

let log : Format.formatter -> t -> unit =
 fun fmt t ->
  let p = Format.pp_print_string fmt in
  match t with
  | Quit _ -> p "quit"
  | Build_import_graph -> p "build_import_graph"
  | Plant_assets -> p "plant_assets"
  | Plant_foreign -> p "plant_foreign"
  | Done -> p "done"
  | Load_configured_dirs -> p "load_configured_dirs"
  | Parse_all -> p "parse_all"
  | Expand_all -> p "expand_all"
  | Eval_all -> p "eval_all"
  | Render_all -> p "render_all"
  | Load_tree _ -> p "load_tree"
  | Parse _ -> p "parse"
  | Expand _ -> p "expand"
  | Eval _ -> p "eval"
  | Render _ -> p "render"
  | Query _ -> p "query"
  | Query_results _ -> p "query_results"
  | Report_errors (errors, _) ->
    let i = Int.to_string @@ List.length errors in
    p @@ "report_errors (" ^ i ^ " errors)"
  | Run_jobs _ -> p "run_jobs"
