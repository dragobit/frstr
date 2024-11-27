(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_prelude
open Forester_core
open Forester_compiler

module Gph = Graph.Imperative.Digraph.Concrete(String)
module Op = Graph.Oper.I(Gph)

include Gph
include Op

let dependents g x =
  if mem_vertex g x then succ g x else []

let dependencies g x =
  if mem_vertex g x then pred g x else []

module Topo = Graph.Topological.Make(Gph)
let topo_fold = Topo.fold

type resolver =
  | Fs of (iri, Eio.Fs.dir_ty Eio.Path.t) Hashtbl.t
  | Text_document of (iri, Lsp.Text_document.t) Hashtbl.t
  | Tree of (iri, Code.tree) Hashtbl.t

let parse_document d =
  let source_path = Lsp.Text_document.documentUri d |> Lsp.Uri.to_path in
  match Parse.parse_string
    ~source: (`File source_path)
    (Lsp.Text_document.text d) with
  | Error _ -> None
  | Ok code ->
    let addr =
      Some
        (
          try
            source_path
            |> Filename.basename
            |> Filename.chop_extension
          with
            | _ -> Eio.traceln "failed to parse document"; exit 1
        )
    in
    Some Code.({ code; source_path = Some source_path; addr })

let parse_path path =
  match Parse.parse_from (`Eio_path path) with
  | Error _ -> None
  | Ok code ->
    let@ _, basename = Option.bind @@ Eio.Path.split path in
    let source_path = path |> Eio.Path.native_exn |> Unix.realpath |> Option.some in
    let addr =
      try
        Some (Filename.chop_extension basename)
      with
        | _ -> Eio.traceln "failed to parse path"; exit 1
    in
    Some Code.({ code; source_path; addr })

let resolve_tree ~host dep resolver : Code.tree option =
  let iri = Iri_scheme.user_iri ~host dep in
  match resolver with
  | Fs tbl ->
    begin
      match Hashtbl.find_opt tbl iri with
      | None -> None
      | Some path -> parse_path path
    end
  | Text_document tbl ->
    begin
      match Hashtbl.find_opt tbl iri with
      | None -> None
      | Some d -> parse_document d
    end
  | Tree tbl -> Hashtbl.find_opt tbl iri

type analysis_env = {
  host: string;
  follow: bool;
  graph: t;
  resolver: resolver;
}

module Analysis_env = Algaeff.Reader.Make(struct type t = analysis_env end)

let rec analyse_tree roots (tree : Code.tree) =
  let addr = tree.addr in
  let code = tree.code in
  let roots =
    Option.fold
      ~none: roots
      ~some: (
        fun x -> x :: roots
      )
      addr
  in
  analyse_code roots code;
  let@ addr = Option.iter @~ addr in
  let graph = (Analysis_env.read ()).graph in
  add_vertex graph addr

and analyse_node
    roots
    (node : Code.node Asai.Range.located)
  =
  let env = Analysis_env.read () in
  let follow = env.follow in
  match node.value with
  | Import (_, dep) ->
    let@ addr = List.iter @~ roots in
    add_edge env.graph dep addr;
    begin
      if follow then
        let host = env.host in
        let resolver = env.resolver in
        match resolve_tree ~host dep resolver with
        | None -> ()
        | Some tree ->
          analyse_tree [] tree
      else ()
    end
  | Subtree (addr, code) -> analyse_tree roots { addr; code; source_path = None }
  | Scope code | Namespace (_, code) | Group (_, code) | Math (_, code) | Let (_, _, code) | Fun (_, code) | Def (_, _, code) ->
    analyse_code roots code
  | Object { methods; _ } | Patch { methods; _ } ->
    let@ _, code = List.iter @~ methods in
    analyse_code roots code
  | Dx_prop (rel, args) ->
    analyse_code roots rel;
    List.iter (analyse_code roots) args
  | Dx_sequent (concl, premises) ->
    analyse_code roots concl;
    List.iter (analyse_code roots) premises
  | Dx_query (_, positives, negatives) ->
    List.iter (analyse_code roots) positives;
    List.iter (analyse_code roots) negatives
  | _ -> ()

and analyse_code
    roots
    code
  =
  List.iter
    (analyse_node roots)
    code

let of_list ~host (trees : Code.tree list) =
  let graph = Gph.create () in
  let env =
    {
      host;
      graph;
      follow = false;
      (* Don't need to read from fs...*)
      resolver = Fs (Hashtbl.create 0)
    }
  in
  let@ () = Analysis_env.run ~env in
  begin
    let@ tree = List.iter @~ trees in
    analyse_tree [] tree
  end;
  (Analysis_env.read ()).graph

let build ~host ?tree resolver =
  let graph = Gph.create () in
  let env =
    match tree with
    | Some _ -> { host; graph; resolver; follow = true }
    | None -> { host; graph; resolver; follow = false }
  in
  let@ () = Analysis_env.run ~env in
  begin
    match tree with
    | Some tree ->
      analyse_tree [] tree
    | None ->
      match resolver with
      | Fs tbl ->
        Hashtbl.iter
          (
            fun _ path ->
              match parse_path path with
              | None -> ()
              | Some tree -> analyse_tree [] tree
          )
          tbl
      | Text_document tbl ->
        Hashtbl.iter
          (
            fun _ doc ->
              match parse_document doc with
              | None -> ()
              | Some tree -> analyse_tree [] tree
          )
          tbl
      | Tree tbl ->
        Hashtbl.iter
          (fun _ tree -> analyse_tree [] tree)
          tbl
  end;
  (Analysis_env.read ()).graph

let resolve_tree
    : resolver -> iri -> Code.tree option
  = fun resolver iri ->
    match resolver with
    | Tree _ -> None
    | Text_document _ -> None
    | Fs tbl ->
      match Hashtbl.find_opt tbl iri with
      | None -> None
      | Some path ->
        match Parse.parse_from (`Eio_path path) with
        | Error _ ->
          None
        | Ok code ->
          let@ _, basename = Option.bind @@ Eio.Path.split path in
          let source_path = path |> Eio.Path.native_exn |> Unix.realpath |> Option.some in
          let addr =
            try
              Some (Filename.chop_extension basename)
            with
              | _ -> Eio.traceln "failed to parse resolve tree"; exit 1
          in
          Some Code.{ code; source_path; addr }
