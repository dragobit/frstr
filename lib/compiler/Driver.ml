(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open State.Syntax
open Action

open struct
  module T = Types
end

let update ?(bail = true) (action : Action.t) (forest : State.t) =
  Action.log action;
  match action with
  | Quit Fail -> if bail then exit 1 else (Done, forest)
  | Quit Finished -> if bail then exit 0 else (Done, forest)
  | Query q ->
    let r = Forest.run_datalog_query forest.graphs q in
    (Query_results r, forest)
  | Query_results _ -> (Done, forest)
  | Report_errors (errors, next_action) ->
    List.iter Error.print errors;
    if Error.any_fatal errors then (Quit Fail, forest) else (next_action, forest)
  | Load_configured_dirs ->
    Phases.load_configured_dirs ~forest;
    (Parse_all, forest)
  | Parse_all ->
    let errors = Phases.parse_all forest in
    (report ~errors ~and_then:Build_import_graph, forest)
  | Build_import_graph ->
    let errors, import_graph = Phases.build_import_graph ~forest in
    (report ~errors ~and_then:Expand_all, {forest with import_graph})
  | Expand_all ->
    let errors = Phases.expand_all forest in
    (report ~errors ~and_then:Eval_all, forest)
  | Expand uri -> begin
    let tree = Option.bind forest.={uri} Tree.code in
    match tree with
    | None -> assert false
    | Some code ->
      let result, errors = Phases.expand forest code in
      forest.={uri} <- Tree result;
      (report ~errors ~and_then:(Eval uri), forest)
  end
  | Render uri ->
    let errors = Phases.render uri in
    (report ~errors ~and_then:Done, forest)
  | Eval_all ->
    let jobs, errors = Phases.eval forest in
    (report ~errors ~and_then:(Run_jobs jobs), forest)
  | Render_all ->
    let errors = Phases.render forest in
    (report ~errors ~and_then:Done, forest)
  | Eval uri ->
    let errors, jobs = Phases.eval_only uri forest in
    (report ~errors ~and_then:(Run_jobs jobs), forest)
  | Plant_assets ->
    let () = Phases.plant_assets ~forest in
    (Done, forest)
  | Plant_foreign ->
    let errors = Phases.implant_foreign ~forest in
    (report ~errors ~and_then:Done, forest)
  | Run_jobs jobs ->
    let () = Phases.run_jobs forest jobs in
    (Render_all, forest)
  | Load_tree path ->
    let doc = Phases.load_tree path in
    let lsp_uri = Tree.Loaded.uri doc in
    let uri = URI.of_lsp_uri ~base:forest.config.url lsp_uri in
    forest.={uri} <- Tree doc;
    (Parse lsp_uri, forest)
  | Parse uri ->
    let uri = URI.of_lsp_uri ~base:forest.config.url uri in
    (Phases.parse forest uri, forest)
  | Done -> (Done, forest)

let run_until_done ?(bail = true) a s : State.t =
  let rec go action state =
    let new_action, new_state = update ~bail action state in
    match action with
    | Quit Fail -> new_state
    | Quit Finished -> new_state
    | Done -> new_state
    | _ -> go new_action new_state
  in
  go a s

let batch_run ~env ~(config : Config.t) ~dev =
  let report action =
    match action with
    | Report_errors (e, _) ->
      List.iter Error.print e;
      if Error.any_fatal e then exit 1
    | _ -> ()
  in
  let forest = State.make ~env ~config ~dev () in
  let action, forest = update Action.Plant_foreign forest in
  report action;
  let action, forest = update Action.Plant_assets forest in
  report action;
  let rec go action state =
    let new_action, new_state = update action state in
    match action with
    | Quit Fail -> exit 1
    | Quit Finished -> exit 0
    | Done -> state
    | _ -> go new_action new_state
  in
  go Load_configured_dirs forest

let language_server ~env ~config =
  let init = State.make ~env ~config ~dev:true () in
  let rec go action state =
    match action with
    | Quit Fail | Quit Finished -> state
    | Done -> state
    | _ ->
      let new_action, new_state = update ~bail:false action state in
      go new_action new_state
  in
  let _ = update Plant_assets init in
  go Load_configured_dirs init
