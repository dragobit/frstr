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

let update (action : Action.t) (forest : State.t) =
  let forest = State.update_history ~forest action in
  Logs.debug (fun m -> m "compiler: %a" Action.log action);
  match action with
  | Quit e -> begin match e with Fail -> exit 1 | Finished -> exit 0 end
  | Query q ->
    let r = Forest.run_datalog_query forest.graphs q in
    Query_results r
  | Query_results _ -> Done
  | Report_errors (_, next_action) -> next_action
  | Load_configured_dirs ->
    Phases.load_configured_dirs ~forest;
    Parse_all
  | Parse_all ->
    let errors = Phases.parse_all forest in
    report ~errors ~and_then:Build_import_graph
  | Build_import_graph ->
    let errors, import_graph = Phases.build_import_graph ~forest in
    forest.import_graph <- import_graph;
    Logs.debug (fun m ->
        m "import graph has %d vertices" (Forest_graph.nb_vertex import_graph));
    report ~errors ~and_then:Expand_all
  | Expand_all ->
    let errors = Phases.expand_all forest in
    report ~errors ~and_then:Eval_all
  | Expand uri -> begin
    let tree = Option.bind forest.={uri} Tree.code in
    match tree with
    | None -> assert false
    | Some code ->
      let result, errors = Phases.expand forest code in
      forest.={uri} <- Tree result;
      report ~errors ~and_then:(Eval uri)
  end
  | Render uri ->
    let errors = Phases.render uri in
    report ~errors ~and_then:Done
  | Eval_all ->
    let jobs, errors = Phases.eval forest in
    report ~errors ~and_then:(Run_jobs jobs)
  | Render_all ->
    let errors = Phases.render forest in
    report ~errors ~and_then:Done
  | Eval uri ->
    let errors, jobs = Phases.eval_only uri forest in
    report ~errors ~and_then:(Run_jobs jobs)
  | Plant_assets ->
    let () = Phases.plant_assets ~forest in
    Done
  | Plant_foreign ->
    let errors = Phases.implant_foreign ~forest in
    report ~errors ~and_then:Done
  | Run_jobs jobs ->
    let () = Phases.run_jobs forest jobs in
    Render_all
  | Load_tree path ->
    let doc = Phases.load_tree path in
    let lsp_uri = Tree.Loaded.uri doc in
    let uri = URI.of_lsp_uri ~base:forest.config.url lsp_uri in
    forest.={uri} <- Tree doc;
    Parse lsp_uri
  | Parse uri ->
    let uri = URI.of_lsp_uri ~base:forest.config.url uri in
    Phases.parse forest uri
  | Done -> Done

let run_until_done a s : State.t =
  let rec go action state =
    let new_action = update action state in
    match action with
    | Quit Fail -> exit 1
    | Quit Finished -> exit 0
    | Done -> state
    | _ -> go new_action state
  in
  go a s

let any_fatal = List.fold_left (fun acc x -> acc || Error.is_fatal x) false

let batch_run ~env ~(config : Config.t) ~dev =
  let forest = State.make ~env ~config ~dev () in
  let _ = update Action.Plant_foreign forest in
  let _ = update Action.Plant_assets forest in
  let rec go action state =
    let new_action = update action state in
    match action with
    | Quit Fail -> exit 1
    | Quit Finished -> exit 0
    | Done -> state
    | Report_errors (errors, _) ->
      assert (List.length errors > 0);
      Logs.debug (fun m -> m "got %d errors" (List.length errors));
      List.iter Error.print errors;
      if any_fatal errors then go (Quit Fail) state else go new_action state
    | _ -> go new_action state
  in
  go Load_configured_dirs forest

let language_server ~env ~config =
  let init = State.make ~env ~config ~dev:true () in
  let rec go action state =
    let new_action = update action state in
    match action with
    | Quit Fail -> exit 1
    | Quit Finished -> exit 0
    | Done -> state
    | _ -> go new_action state
  in
  let _ = update Plant_assets init in
  (* TODO: this ought to implant the foreign trees as well *)
  go Load_configured_dirs init
