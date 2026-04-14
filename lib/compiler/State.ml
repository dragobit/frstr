(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Tree
open Forester_core

open struct
  module T = Types
end

type resource = T.content T.resource

type t = {
  env: Eio_unix.Stdenv.base;
  dev: bool;
  config: Config.t;
  config_path: string option;
  index: Tree.t URI.Tbl.t;
  diagnostics: Error.t list URI.Tbl.t;
  graphs: (module Forest_graphs.S);
  import_graph: Forest_graph.t;
  dependency_cache: Cache.t;
  resolver: string URI.Tbl.t;
  search_index: Forester_search.Index.t;
  usages: (Tree.exports, URI.t Forester_core.Range.located) Hashtbl.t;
  history: Action.t list;
  hosts: (string, unit) Hashtbl.t;
  suggestions: URI.t URI.Tbl.t;
}

let make ~(env : Eio_unix.Stdenv.base) ~(config : Config.t) ~(dev : bool)
    ?config_path ?(graphs = (module Forest_graphs.Make () : Forest_graphs.S))
    ?(import_graph = Forest_graph.create ~size:1000 ())
    ?(resolver = URI.Tbl.create 1000) ?(index = URI.Tbl.create 1000)
    ?(diagnostics = URI.Tbl.create 1000) ?(usages = Hashtbl.create 1000)
    ?(search_index = Forester_search.Index.create [])
    ?(dependency_cache = Cache.empty) ?(hosts = Hashtbl.create 10)
    ?(suggestions = URI.Tbl.create 1000) () =
  {
    env;
    dev;
    config;
    config_path;
    index;
    diagnostics;
    resolver;
    import_graph;
    graphs;
    search_index;
    dependency_cache;
    usages;
    hosts;
    suggestions;
    history = [];
  }

module Syntax = struct
  (* ? for diagnostics*)
  let ( .?{} ) state uri =
    Option.value ~default:[] (URI.Tbl.find_opt state.diagnostics uri)

  let ( .?{}<- ) state uri diagnostics =
    URI.Tbl.add state.diagnostics uri diagnostics

  let ( .?+{}<- ) state uri diagnostics =
    URI.Tbl.add state.diagnostics uri diagnostics

  let ( .={} ) state uri = URI.Tbl.find_opt state.index uri

  let ( .={}<- ) state uri tree =
    match state.={uri} with
    | None -> URI.Tbl.replace state.index uri tree
    | Some existing ->
      if
        Option.(compare Grace.Source.compare)
          (Tree.source tree) (Tree.source existing)
        = 0
        && Tree.(equal_phases tree existing)
      then
        let () = state.?{uri} <- [Error.duplicate_tree ~uri] in
        URI.Tbl.replace state.index uri tree
      else URI.Tbl.replace state.index uri tree
  (* URI.Tbl.replace state.index uri item *)

  (* / for units*)
  let ( ./{} ) state uri =
    Option.bind (URI.Tbl.find_opt state.index uri) Tree.get_units

  (*
  (* updating units*)
  let ( ./{}<- ) state uri units : _ result =
    match URI.Tbl.find_opt state.index uri with
    | None ->
      error
      @@ Diagnostic.createf Error ~code:`Internal_error
           "Updating units: %a not found" URI.pp uri
    | Some (Document _) | Some (Parsed _) ->
      error
      @@ Diagnostic.createf Error ~code:`Internal_error
           "%a has not been expanded yet" URI.pp uri
    | Some (Expanded expanded) ->
      ok @@ URI.Tbl.replace state.index uri (Expanded {expanded with units})
    | Some (Resource _) -> Ok ()
    *)

  (* @ for article/resource *)
  let ( .@{} ) state uri =
    match URI.Tbl.find_opt state.index uri with
    | Some (Tree {phase = Evaluated; tree; _}) -> Some tree.resource
    | _ -> None
end

open Syntax

let update_history ~forest action =
  {forest with history = action :: forest.history}

let find_opt state uri = URI.Tbl.find_opt state.index uri
let to_seq state = URI.Tbl.to_seq state.index

let get_all_unparsed ~forest =
  forest.index |> URI.Tbl.to_seq_values |> Seq.filter is_unparsed

let get_all_code ~forest =
  forest.index |> URI.Tbl.to_seq
  |> Seq.filter_map (fun (uri, code) ->
      match to_code code with
      | None -> None
      | Some code -> Some (uri, nodes code))

let get_all_unexpanded ~forest =
  forest.index |> URI.Tbl.to_seq_values |> Seq.filter is_unexpanded

let get_all_expanded ~forest =
  forest.index |> URI.Tbl.to_seq
  |> Seq.filter_map (fun (uri, tree) ->
      match to_syn tree with None -> None | Some tree -> Some (uri, tree))

let get_all_unevaluated ~forest =
  forest.index |> URI.Tbl.to_seq
  |> Seq.filter_map (fun (uri, tree) ->
      if is_unevaluated tree then Some (uri, tree) else None)

let get_all_articles : t -> T.content T.article Seq.t =
 fun state -> state.index |> URI.Tbl.to_seq_values |> Seq.filter_map to_article

let get_all_evaluated : t -> evaluated Seq.t =
 fun state ->
  state.index |> URI.Tbl.to_seq_values |> Seq.filter_map to_evaluated

let get_all_resources : t -> T.content T.resource Seq.t =
 fun state -> state.index |> URI.Tbl.to_seq_values |> Seq.filter_map to_resource

let get_resource state uri =
  match state.={uri} with None -> None | Some tree -> to_resource tree

let get_code state uri =
  match state.={uri} with None -> None | Some tree -> to_code tree

let get_article : forest:t -> URI.t -> T.content T.article option =
 fun ~forest uri ->
  match URI.Tbl.find_opt forest.index uri with
  | None -> None
  | Some tree -> Tree.to_article tree

let resolve ~forest ~uri = URI.Tbl.find_opt forest.resolver uri

let section_symbol = "§"

let rec get_expanded_title ?scope ?(flags = T.{empty_when_untitled = false})
    (frontmatter : _ T.frontmatter) forest =
  let short_title =
    match frontmatter.title with
    | Some content -> content
    | None when not flags.empty_when_untitled -> begin
      match frontmatter.uri with
      | Some uri -> T.Content [T.Uri uri]
      | _ -> T.Content [T.Text "Untitled"]
    end
    | _ -> T.Content []
  in
  Option.value ~default:short_title
  @@
  match frontmatter.designated_parent with
  | Some parent_uri
    when not (Option.equal URI.equal scope frontmatter.designated_parent) ->
    let@ parent = Option.map @~ get_article ~forest parent_uri in
    let parent_title = get_expanded_title parent.frontmatter forest in
    let parent_link =
      T.Link {href = parent_uri; content = parent_title; range = None}
    in
    let chevron = T.Text " › " in
    T.map_content (fun xs -> parent_link :: chevron :: xs) short_title
  | _ -> None

let get_content_of_transclusion ~forest (transclusion : T.transclusion) =
  match transclusion.target with
  | Full flags ->
    let@ article = Option.map @~ get_article ~forest transclusion.href in
    T.Content [T.Section (T.article_to_section article ~flags)]
  | Mainmatter ->
    let@ article = Option.map @~ get_article ~forest transclusion.href in
    article.mainmatter
  | Title flags ->
    Option.some
    @@ begin match get_article ~forest transclusion.href with
    | None -> T.Content [T.Uri transclusion.href]
    | Some article -> get_expanded_title ~flags article.frontmatter forest
    end
  | Taxon ->
    let@ article = Option.map @~ get_article ~forest transclusion.href in
    let default = T.Content [T.Text section_symbol] in
    Option.value ~default article.frontmatter.taxon

let get_section ~forest (transclusion : T.transclusion) :
    T.(content section) option =
  match transclusion.target with
  | Full flags ->
    let@ article = Option.map @~ get_article ~forest transclusion.href in
    T.
      {
        flags;
        frontmatter = article.frontmatter;
        mainmatter = article.mainmatter;
      }
  | Mainmatter ->
    let@ article = Option.map @~ get_article ~forest transclusion.href in
    T.article_to_section article
  | _ ->
    (* NOTE: If you are reading this: Think again about what transclusion
             you passed to this function. At time of writing, I think this
             should never happen. *)
    assert false

let get_title_or_content_of_vertex ?(not_found = fun _ -> None) vertex forest =
  match vertex with
  | T.Content_vertex content -> Some content
  | T.Uri_vertex uri -> begin
    match get_article ~forest uri with
    | Some article -> article.frontmatter.title
    | None -> not_found uri
  end

(* A list of mistakes that a user might make when typing a given URI. For
   example, they might type "https://www.forester-notes.com/005P" instead of
   "https://www.forester-notes.com/005P/".
*)
let wrong_variants_for_uri uri =
  let components = URI.path_components uri in
  match List.rev components with
  | "" :: rest ->
    [
      URI.with_path_components (List.rev rest) uri;
      URI.with_path_components (components @ ["index.html"]) uri;
      URI.with_path_components (components @ ["index.xml"]) uri;
    ]
  | _ -> []

type uri_suggestion = Ok | Not_found of {suggestion: URI.t option}

let suggestion_for_uri uri forest =
  match URI.host uri with
  | None -> Ok
  | Some host -> (
    match Hashtbl.find_opt forest.hosts host with
    | None -> Ok
    | Some () -> (
      match URI.Tbl.find_opt forest.index uri with
      | Some _ -> Ok
      | None -> Not_found {suggestion = URI.Tbl.find_opt forest.suggestions uri}
      ))

let plant_resource :
    ?route_locally:bool ->
    ?include_in_manifest:bool ->
    T.content T.resource ->
    forest:t ->
    unit =
 fun ?(route_locally = true) ?(include_in_manifest = true) resource ~forest ->
  let module Graphs = (val forest.graphs) in
  Forest.analyse_resource forest.graphs resource;
  let@ uri = Option.iter @~ T.uri_for_resource resource in
  Logs.debug (fun m -> m "planting resource %a" URI.pp uri);
  let uri = URI.canonicalise uri in
  (* Seems dodgy if this isn't already canonical! *)
  Graphs.register_uri uri;
  begin
    let@ host = Option.iter @~ URI.host uri in
    Hashtbl.add forest.hosts host ()
  end;
  begin
    let@ wrong_variant = List.iter @~ wrong_variants_for_uri uri in
    URI.Tbl.add forest.suggestions wrong_variant uri
  end;
  match forest.={uri} with
  | None ->
    forest.={uri} <-
      Tree
        {
          phase = Evaluated;
          tree = {resource; route_locally; include_in_manifest; expanded = None};
          source = None;
        }
  | Some (Tree {phase; tree; source}) -> begin
    match phase with
    | Expanded ->
      forest.={uri} <-
        Tree
          {
            phase = Evaluated;
            tree =
              {
                resource;
                route_locally;
                include_in_manifest;
                expanded = Some tree;
              };
            source;
          }
    | Loaded | Evaluated | Parsed -> assert false
  end
