(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_prelude

open struct
  module T = Types
  module R = Resolver
  include Base
end

type source = [`File of string | `String of Grace.Source.string_source]
let show_source : source -> string = function
  | `File string -> "file: " ^ string
  | `String {name; _} ->
    Option.fold name
      ~some:(fun s -> "String " ^ s)
      ~none:"<anonymous tree (shouldn't happen)>"

type exports = (R.P.data, Grace.Range.t option) Trie.t

type loaded = Lsp.Text_document.t
type parsed = Code.t
type expanded = {nodes: Syn.t; code: Code.t; units: exports}
type evaluated = {
  resource: T.content T.resource;
  route_locally: bool;
  include_in_manifest: bool;
  expanded: expanded option;
}

type 'a tag =
  | Loaded : loaded tag
  | Parsed : parsed tag
  | Expanded : expanded tag
  | Evaluated : evaluated tag

type 'a tree = {phase: 'a tag; tree: 'a; source: source}

module Loaded = struct
  type t = loaded tree
  let create : source:source -> loaded -> t =
   fun ~source tree -> {tree; phase = Loaded; source}
  let source {source; _} = source
  let uri {tree; _} = Lsp.Text_document.documentUri tree
end

module Parsed = struct
  type t = parsed tree
  let create : source:source -> parsed -> t =
   fun ~source tree -> {tree; phase = Parsed; source}
  let source {source; _} = source
  let nodes ({tree; _} : t) = tree
end

module Expanded = struct
  type t = expanded tree
  let create : source:source -> expanded -> t =
   fun ~source tree -> {tree; phase = Expanded; source}
  let source {source; _} = source
  let nodes {tree = {nodes; _}; _} = nodes
end

module Evaluated = struct
  type t = evaluated tree
  let create ?(route_locally = true) ?(include_in_manifest = true) ?expanded
      ~source (resource : _ T.resource) =
    let tree =
      let expanded =
        match expanded with Some expanded -> Some expanded.tree | None -> None
      in
      {resource; route_locally; include_in_manifest; expanded}
    in
    {tree; phase = Evaluated; source}

  let source {source; _} = source
end

type t = Tree : 'a tree -> t

type phase = Phase : 'a tag -> phase

let source : t -> _ = function Tree {source; _} -> source

let path = function
  | Tree {source = `File path; _} -> path
  | Tree {source = `String {name; _}; _} ->
    Option.value name ~default:"<anonymous>"

let phase : type a. a tree -> phase = function
  | {phase; _} -> begin
    match phase with
    | Loaded -> Phase Loaded
    | Parsed -> Phase Parsed
    | Expanded -> Phase Expanded
    | Evaluated -> Phase Evaluated
  end

let equal_phases =
 fun (Tree {phase = phase1; _}) (Tree {phase = phase2; _}) ->
  match (phase1, phase2) with
  | Loaded, Loaded -> true
  | Parsed, Parsed -> true
  | Expanded, Expanded -> true
  | Evaluated, Evaluated -> true
  | _ -> false

let lsp_uri : t -> Lsp.Uri.t = function
  | Tree {tree; phase; source} -> begin
    match phase with
    | Loaded -> Lsp.Text_document.documentUri tree
    | Parsed | Expanded | Evaluated -> begin
      match source with
      | `File string -> Lsp.Uri.of_string string
      | `String {name; _} ->
        Option.fold name ~some:Lsp.Uri.of_string ~none:(failwith "Tree.lsp_uri")
    end
  end

let document : t -> loaded option = function
  | Tree {phase; tree; _} -> begin
    match phase with Loaded -> Some tree | _ -> None
  end

let of_code : path:string -> Code.t -> t =
 fun ~path nodes -> Tree {phase = Parsed; tree = nodes; source = `File path}

let of_doc : Lsp.Text_document.t -> t =
 fun doc ->
  let uri = Lsp.Text_document.documentUri doc in
  let path = Lsp.Uri.to_path uri in
  Tree {phase = Loaded; tree = doc; source = `File path}

let of_syn ~source syn = Tree {phase = Expanded; tree = syn; source}

let syn = function {tree; _} -> tree.nodes

let get_syn = function
  | Tree {phase = Expanded; tree; _} -> Some (tree.nodes : Syn.t)
  | Tree {phase = Evaluated; tree; _} -> begin
    match tree.expanded with
    | Some expanded -> Some expanded.nodes
    | None -> None
  end
  | _ -> None

let resource : t -> T.content T.resource option = function
  | Tree {phase; tree; _} -> begin
    match phase with
    | Loaded -> None
    | Parsed -> None
    | Expanded -> None
    | Evaluated -> Some tree.resource
  end

let to_expanded : t -> expanded option = function
  | Tree {phase; tree; _} -> begin
    match phase with
    | Expanded -> Some (tree : expanded)
    | Evaluated -> tree.expanded
    | _ -> None
  end

let evaluated : t -> evaluated option = function
  | Tree {phase; tree; _} -> begin
    match phase with
    | Loaded | Parsed | Expanded -> None
    | Evaluated -> Some tree
  end

let article : t -> T.content T.article option = function
  | Tree {phase; tree; _} -> begin
    match phase with
    | Loaded | Parsed | Expanded -> None
    | Evaluated -> begin
      match tree.resource with T.Article a -> Some a | _ -> None
    end
  end

let get_frontmatter : t -> T.content T.frontmatter option = function
  | Tree {phase; tree; _} -> begin
    match phase with
    | Evaluated -> begin
      match tree with
      | {resource = Types.Article {frontmatter; _}; _} -> Some frontmatter
      | _ -> None
    end
    | _ -> None
  end

let code : t -> Code.t tree option = function
  | Tree ({phase; tree; source} as t) -> begin
    match phase with
    | Loaded -> None
    | Parsed -> Some t
    | Evaluated -> begin
      match tree.expanded with
      | None -> None
      | Some tree -> Some {phase = Parsed; tree = tree.code; source}
    end
    | Expanded -> Some {phase = Parsed; tree = tree.code; source}
  end

let nodes : Code.t tree -> Code.t = function {tree; _} -> tree

let syn : t -> expanded tree option = function
  | Tree {phase; tree; source} -> begin
    match phase with
    | Loaded -> None
    | Parsed -> None
    | Expanded -> Some {phase = Expanded; tree; source}
    | Evaluated -> (
      match tree.expanded with
      | Some expanded -> Some {tree = expanded; phase = Expanded; source}
      | None -> None)
  end

let units : t -> exports option = function
  | Tree {phase; tree; _} -> (
    match phase with
    | Loaded -> None
    | Parsed -> None
    | Expanded -> Some tree.units
    | Evaluated -> begin
      match tree.expanded with Some {units; _} -> Some units | None -> None
    end)

let is_parsed = function
  | Tree {phase; _} -> begin match phase with Loaded -> false | _ -> true end

let is_unparsed = is_parsed >>> not

let is_expanded = function
  | Tree {phase; _} -> begin
    match phase with Loaded | Parsed -> false | Expanded | Evaluated -> true
  end

let is_unexpanded = is_expanded >>> not

let is_evaluated = function
  | Tree {phase; _} -> begin
    match phase with Loaded | Parsed | Expanded -> false | Evaluated -> true
  end

let is_unevaluated = is_evaluated >>> not

let is_asset : t -> bool = function
  | Tree {phase; tree; _} -> begin
    match phase with
    | Loaded | Parsed | Expanded -> false
    | Evaluated -> begin
      match tree.resource with T.Asset _ -> true | _ -> false
    end
  end

let update_units : type a.
    a tree -> exports -> (a tree, [`Internal_error] Diagnostic.t) result =
 fun ({phase; tree; _} as t) units ->
  match phase with
  | Loaded | Parsed ->
    error
    @@ Diagnostic.createf Error ~code:`Internal_error
         "can't update units for this item. It has not been expanded yet"
  | Expanded -> ok @@ {t with tree = {tree with units}}
  | Evaluated -> (
    match tree.expanded with
    | None ->
      error
      @@ Diagnostic.createf Error ~code:`Internal_error
           "can't update units for this item. It is not a tree."
    | Some expanded ->
      ok @@ {t with tree = {tree with expanded = Some {expanded with units}}})
