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

type exports = (R.P.data, Grace.Range.t option) Trie.t

type loaded = Lsp.Text_document.t
type parsed = Code.t

type expanded = {nodes: Syn.t; code: Code.t; units: exports [@opaque]}
[@@deriving show]

type evaluated = {
  resource: T.content T.resource;
  route_locally: bool;
  include_in_manifest: bool;
  expanded: expanded option;
}
[@@deriving show]

type 'a tag =
  | Loaded : loaded tag
  | Parsed : parsed tag
  | Expanded : expanded tag
  | Evaluated : evaluated tag

type 'a tree = {phase: 'a tag; tree: 'a; source: Grace.Source.t option}

type t = Tree : 'a tree -> t

let source : t -> Grace.Source.t option = function
  | Tree {phase; tree; source} -> source

let equal_phases =
 fun (Tree {phase = phase1; _}) (Tree {phase = phase2; _}) ->
  match (phase1, phase2) with
  | Loaded, Loaded -> true
  | Parsed, Parsed -> true
  | Expanded, Expanded -> true
  | Evaluated, Evaluated -> true
  | _ -> false

let lsp_uri : loaded tree -> Lsp.Uri.t = function
  | {phase; tree; source} -> Lsp.Text_document.documentUri tree

let to_doc : t -> loaded option = function
  | Tree {phase; tree; source} -> begin
    match phase with
    | Loaded -> Some tree
    | Parsed -> None
    | Expanded -> None
    | Evaluated -> None
  end

let of_code : source:Grace.Source.t -> Code.t -> Code.t tree =
 fun ~source nodes -> {phase = Parsed; tree = nodes; source = Some source}

let of_doc : Lsp.Text_document.t -> loaded tree =
 fun doc ->
  let uri = Lsp.Text_document.documentUri doc in
  let path = Lsp.Uri.to_path uri in
  {phase = Loaded; tree = doc; source = Some (`File path)}

let of_syn ~source syn = {phase = Expanded; tree = syn; source}
let of_resource ~source resource = {phase = Evaluated; tree = resource; source}

let show_phase = function
  | Loaded -> "loaded"
  | Parsed -> "parsed"
  | Expanded -> "expanded"
  | Evaluated -> "evaluated"

let to_resource : t -> T.content T.resource option = function
  | Tree {phase; tree; _} -> begin
    match phase with
    | Loaded -> None
    | Parsed -> None
    | Expanded -> None
    | Evaluated -> Some tree.resource
  end

let to_evaluated : t -> evaluated option = function
  | Tree {phase; tree; _} -> begin
    match phase with
    | Loaded | Parsed | Expanded -> None
    | Evaluated -> Some tree
  end

let to_article : t -> T.content T.article option = function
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

let to_code : t -> Code.t tree option = function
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

let to_syn : t -> expanded tree option = function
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

let get_units : t -> exports option = function
  | Tree {phase; tree; _} -> (
    match phase with
    | Loaded -> None
    | Parsed -> None
    | Expanded -> Some tree.units
    | Evaluated -> begin
      match tree.expanded with Some {units; _} -> Some units | None -> None
    end)

let is_unparsed = function
  | Tree {phase; _} -> begin match phase with Loaded -> true | _ -> false end

let is_parsed tree = not @@ is_unparsed tree

let is_unexpanded = function
  | Tree {phase; _} -> begin
    match phase with Loaded | Parsed -> true | Expanded | Evaluated -> false
  end

let is_expanded tree = not @@ is_unexpanded tree

let is_unevaluated = function
  | Tree {phase; _} -> begin
    match phase with Loaded | Parsed | Expanded -> true | Evaluated -> false
  end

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
