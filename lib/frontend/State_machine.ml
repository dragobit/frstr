(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_prelude
open Forester_core
open Forester_forest

module T = Types

type 'a action =
  | Quit
  | Build_import_graph
  | Build_dependency_graph of iri
  | Do_nothing
  | Load_all
  | Parse_all
  | Expand_all
  | Eval_all
  | Expand_only of iri
  | Eval_only of iri
  | Parse of iri
  | Get of (('a Render.target [@opaque ]) * iri)
  | Query of (string, Vertex.t) Datalog_expr.query
  | Cache_results of (Vertex_set.t [@opaque ])
[@@deriving show]

type state = State.t

let run_query (state : state) q =
  Forest.run_datalog_query state.graphs q

type ('r, 'e) result =
  | Nothing
  | Vertex_set of Vertex_set.t
  | Render_result of 'r
  | Error of 'e

let update
    : type a. a action -> state -> (a action * state * (a, _) result)
  = fun msg state ->
    (*  HACK: *)
    Logs.debug (fun m -> m "Updating: %a@." (pp_action (fun fmt _ -> Format.(fprintf fmt "%a" pp_print_nothing ()))) msg);
    match msg with
    | Query q ->
      let r = run_query state q in
      (Cache_results r, state, Vertex_set r)
    | Get (target, iri) ->
      begin
        match Forest.get_article iri state.resources with
        | Some article ->
          let result =
            try
              Render_result
                (
                  Render.render
                    ~dev: true
                    state
                    target
                    (Article article)
                )
            with
              | _ -> Error (`Failed_to_render iri)
          in
          (Do_nothing, state, result)
        | None -> (Do_nothing, state, Error (`Not_found iri))
      end
    | Quit -> exit 0
    | Load_all ->
      (Parse_all, Compilation_phases.load_configured_dirs state, Nothing)
    | Parse_all ->
      (
        Build_import_graph,
        Compilation_phases.parse ~quit_on_error: false state,
        Nothing
      )
    | Build_import_graph ->
      (
        Expand_all,
        Compilation_phases.build_import_graph state,
        Nothing
      )
    | Build_dependency_graph iri ->
      (
        Expand_only iri,
        Compilation_phases.build_import_graph_for ~addr: iri state,
        Nothing
      )
    | Expand_all ->
      (
        Eval_all,
        Compilation_phases.expand ~quit_on_error: false state,
        Nothing
      )
    | Expand_only iri ->
      (
        Eval_only iri,
        Compilation_phases.expand_only iri state,
        Nothing
      )
    | Eval_all ->
      (
        Do_nothing,
        Compilation_phases.eval ~dev: true state,
        Nothing
      )
    | Eval_only iri ->
      (
        Do_nothing,
        Compilation_phases.eval_only iri state,
        Nothing
      )
    | Parse _
    | Cache_results _ ->
      (Do_nothing, state, Nothing)
    | Do_nothing ->
      (Do_nothing, state, Nothing)

let update' msg state =
  match update msg state with
  | (a, b, _) -> (a, b)

let should_quit msg = match msg with Quit -> true | _ -> false

let rec run (msg, state) =
  if should_quit msg then exit 0
  else
    let (next_action, new_state, _result) = update msg state in
    run (next_action, new_state)

let run_until check (action, state) : state * ('r, 'e) result =
  let rec go action state =
    match update action state with
    | (new_action, new_state, result) ->
      if check = action then (new_state, result)
      else
        go new_action new_state
  in
  go action state

let rec force
    : ' action list -> state -> ('r, 'e) result
  = fun msgs state ->
    match msgs with
    | [] -> Nothing
    | msg :: msgs' ->
      let _new_action, new_state = update' msg state in
      force msgs' new_state

let language_server
    : state -> unit
  = fun _ -> ()

let log_warning ex = Logs.warn (fun f -> f "%a" Eio.Exn.pp ex)

(* let get state target iri = *)
(*   update (Get (target, iri)) state *)
(*   |> fun (_, _, res) -> res *)

let render = function
  | Render_result html ->
    Cohttp_eio.Server.respond_string
      ~status: `OK
      ~body: (
        Format.asprintf
          "%a"
          Pure_html.pp
          html
      )
      ()
  | Nothing ->
    Cohttp_eio.Server.respond_string
      ~status: `OK
      ~body: (
        Format.asprintf
          "got nothing"
      )
      ()
  | Vertex_set _ ->
    Cohttp_eio.Server.respond_string
      ~status: `OK
      ~body: (
        Format.asprintf
          "got a vertex set. This is unexpected. Please report this bug."
      )
      ()
  | Error (`Failed_to_render iri) ->
    Cohttp_eio.Server.respond_string
      ~status: `OK
      ~body: (
        Format.asprintf
          "Failed to render %a"
          pp_iri
          iri
      )
      ()
  | Error (`Not_found iri) ->
    Cohttp_eio.Server.respond_string
      ~status: `OK
      ~body: (
        Format.asprintf
          "could not find %a@."
          pp_iri
          iri
      )
      ()

let render_tree ~env ~config ~dev target iri =
  let (forest, _) =
    (Build_dependency_graph iri, Compilation_phases.init ~env ~config)
    |> run_until Do_nothing
  in
  match Forest.get_article iri forest.resources with
  | None -> ""
  | Some article ->
    Format.asprintf "%a" Render.(pp ~dev forest target) (Article article)

let serve
    : env: Eio_unix.Stdenv.base -> state -> unit
  = fun ~env state ->
    let@ sw = Eio.Switch.run ?name: None in
    let port = ref 8080 in
    let state = ref state in
    let handler _ request _ =
      let state = !state in
      match Http.Request.resource request with
      | "/" ->
        begin
          let home =
            Option.bind
              (
                Option.map
                  (Iri_scheme.user_iri ~host: state.config.host)
                  state.config.home
              )
              (fun iri -> Forest.get_article iri state.resources)
          in
          match home with
          | None ->
            Cohttp_eio.Server.respond_string
              ~status: `OK
              ~body: (
                Format.asprintf
                  "not found"
              )
              ()
          | Some r ->
            Cohttp_eio.Server.respond_string
              ~status: `OK
              ~body: (
                Format.asprintf "%a" Render.(pp ~dev: true state HTML) (Article r)
              )
              ()
        end
      | path ->
        let path =
          let len = String.length path in
          String.sub path 1 (len - 1)
        in
        let iri = Iri_scheme.user_iri ~host: state.config.host path in
        match Forest.get_article iri state.resources with
        | None ->
          Cohttp_eio.Server.respond_string
            ~status: `Not_found
            ~body: (
              Format.asprintf
                "not found"
            )
            ()
        | Some r ->
          Cohttp_eio.Server.respond_string
            ~status: `OK
            ~body: (
              Format.asprintf "%a" Render.(pp ~dev: true state HTML) (Article r)
            )
            ()
    in
    let socket =
      Eio.Net.listen
        env#net
        ~sw
        ~backlog: 128
        ~reuse_addr: true
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, !port))
    and server = Cohttp_eio.Server.make ~callback: handler ()
    in
    Cohttp_eio.Server.run socket server ~on_error: log_warning
