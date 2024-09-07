open Forester_prelude
open Forester_core

module T = Xml_tree
module Q = Query

module type S = sig
  val plant_article : T.content T.article -> unit
  val get_article : Iri.t -> T.content T.article option

  val get_expanded_title : ?scope: iri -> T.content T.frontmatter -> T.content
  val get_content_of_transclusion : T.content T.transclusion -> T.content
  val get_title_or_content_of_vertex : modifier: T.modifier -> T.content T.vertex -> T.content option
  val run_query : T.query -> Vertex_set.t
end

type article = T.content T.article

module type Storage = sig
    (* type ('a, 'b) t *)
    type t
    val handle: t
    val mem: t -> Iri.t -> bool
    val add: t -> Iri.t -> article -> unit
    val find_opt:  t -> Iri.t -> article option
end

module Hashtbl_storage: Storage = struct
  type t = (Iri.t, article) Hashtbl.t

  let handle = Hashtbl.create 1000
  let mem = Hashtbl.mem
  let add = Hashtbl.add
  let find_opt = Hashtbl.find_opt
end

module Make (Storage: Storage) (Graphs: Forest_graphs.S) : S = struct
  type article = T.content T.article
  let articles = Storage.handle

  let rec analyse_content_node (scope : Iri.t) (node : 'a T.content_node) : unit =
    match node with
    | Text _ | CDATA _ | Results_of_query _ | TeX_cs _ | Img _ | Contextual_number _ -> ()
    | Transclude transclusion ->
      analyse_transclusion scope transclusion
    | Xml_elt elt ->
      analyse_content scope elt.content
    | Section section ->
      analyse_section scope section
    | Link link ->
      Graphs.add_edge Q.Rel.links ~source: (Iri_vertex scope) ~target: (Iri_vertex link.href);
      analyse_content scope link.content
    | Prim (_, content) ->
      analyse_content scope content
    | KaTeX (_, content) ->
      analyse_content scope content
    | Resource resource ->
      analyse_resource scope resource

  and analyse_resource scope resource =
    analyse_content scope resource.content

  and analyse_transclusion (scope : Iri.t) (transclusion : T.content T.transclusion) : unit =
    match transclusion.target with
    | Full _ | Mainmatter ->
      Graphs.add_edge Q.Rel.transclusion ~source: (Iri_vertex scope) ~target: (Iri_vertex transclusion.href)
    | Title | Taxon -> ()

  and analyse_content (scope : Iri.t) (Content content : T.content) : unit =
    content |> List.iter @@ analyse_content_node scope

  and analyse_attribution (scope : Iri.t) (attr : _ T.attribution) =
    let rel =
      match attr.role with
      | Author -> Q.Rel.authors
      | Contributor -> Q.Rel.contributors
    in
    Graphs.add_edge rel ~source: (Iri_vertex scope) ~target: attr.vertex;
    analyse_vertex scope attr.vertex

  and analyse_vertex scope = function
    | Iri _ -> ()
    | Vertex content -> analyse_content scope content

  and analyse_tag (scope : Iri.t) (tag : _ T.vertex) =
    analyse_vertex scope tag;
    Graphs.add_edge Q.Rel.tags ~source: (Iri_vertex scope) ~target: tag

  and analyse_taxon (scope : Iri.t) (taxon_opt : _ T.vertex option) =
    let@ taxon = Option.iter @~ taxon_opt in
    analyse_vertex scope taxon;
    Graphs.add_edge Q.Rel.taxa ~source: (Iri_vertex scope) ~target: taxon

  and analyse_attributions (scope : Iri.t) (attrs : _ T.attribution list) =
    attrs |> List.iter @@ analyse_attribution scope

  and analyse_tags (scope : Iri.t) (tags : _ T.vertex list) =
    tags |> List.iter @@ analyse_tag scope

  and analyse_frontmatter (fm : T.content T.frontmatter) : unit =
    let@ scope = Option.iter @~ fm.iri in
    Graphs.register_iri scope;
    analyse_content scope fm.title;
    analyse_taxon scope fm.taxon;
    analyse_attributions scope fm.attributions;
    analyse_tags scope fm.tags;
    analyse_metas scope fm.metas;
    analyse_sets scope fm.sets

  and analyse_metas (scope : Iri.t) (metas : (string * T.content) list) : unit =
    metas |> List.iter @@ analyse_meta scope

  and analyse_meta (scope : Iri.t) (_, content) : unit =
    analyse_content scope content

  and analyse_sets (scope : Iri.t) (sets : string list) : unit =
    sets |> List.iter @@ analyse_set scope

  and analyse_set (scope : Iri.t) (set : string) : unit =
    Graphs.add_vertex set (Iri_vertex scope)

  and analyse_section (scope : Iri.t) (section : T.content T.section) : unit =
    begin
      let@ target = Option.iter @~ section.frontmatter.iri in
      Graphs.add_edge Q.Rel.transclusion ~source: (Iri_vertex scope) ~target: (Iri_vertex target)
    end;
    analyse_frontmatter section.frontmatter;
    analyse_content (Option.value ~default: scope section.frontmatter.iri) section.mainmatter

  let analyse_article (article : article) : unit =
    analyse_frontmatter article.frontmatter;
    let@ scope = Option.iter @~ article.frontmatter.iri in
    analyse_content scope article.mainmatter;
    analyse_content scope article.backmatter

  let plant_article (article : article) : unit =
    analyse_article article;
    let@ iri = Option.iter @~ article.frontmatter.iri in
    match Storage.mem articles iri with
    | false ->
      Storage.add articles iri article
    | true ->
      Reporter.emitf Duplicate_tree "Already planted tree at address %a" pp_iri iri

  let get_article addr =
    Storage.find_opt articles addr

  let get_article_exn addr =
    match get_article addr with
    | Some article -> article
    | None ->
      Reporter.fatalf Tree_not_found "Could not find tree %a" Iri.pp addr

  module Query_engine = Query_engine.Make(Graphs)
  include Query_engine

  let section_symbol = "§"

  let rec get_expanded_title ?scope (frontmatter : _ T.frontmatter) =
    let T.Content short_title = frontmatter.title in
    match frontmatter.designated_parent with
    | Some parent_addr when not (scope = frontmatter.designated_parent) ->
      begin
        match get_article @@ parent_addr with
        | None -> T.Content short_title
        | Some parent ->
          let parent_title = get_expanded_title parent.frontmatter in
          let parent_link = T.Link { href = parent_addr; content = parent_title } in
          let chevron = T.Text " › " in
          T.Content (parent_link :: chevron :: short_title)
      end
    | _ -> T.Content short_title

  let get_title_or_content_of_vertex ~modifier vertex =
    let@ (Content content) =
      Option.map @~
        match vertex with
        | T.Vertex content -> Some content
        | T.Iri iri ->
          let@ article = Option.map @~ get_article iri in
          article.frontmatter.title
    in
    T.Content (T.apply_modifier_to_content modifier content)

  let get_content_of_transclusion (transclusion : T.content T.transclusion) =
    let content =
      match transclusion.target with
      | T.Full (flags, overrides) ->
        let article = get_article_exn transclusion.href in
        T.Content [T.Section (T.article_to_section article ~flags ~overrides)]
      | Mainmatter ->
        let article = get_article_exn transclusion.href in
        article.mainmatter 
      | Title ->
        begin
          match get_article transclusion.href with
          | None -> T.Content [T.Text (Format.asprintf "%a" Iri.pp transclusion.href)]
          | Some article -> get_expanded_title article.frontmatter
        end
      | Taxon ->
        let article = get_article_exn transclusion.href in
        let content_opt =
          let@ taxon = Option.bind article.frontmatter.taxon in
          match taxon with
          | T.Vertex content -> Some content
          | T.Iri iri ->
            let@ taxon_article = Option.map @~ get_article iri in
            taxon_article.frontmatter.title
        in
        let default = T.Content [T.Text section_symbol] in
        Option.value ~default content_opt
    in
    T.map_content (T.apply_modifier_to_content transclusion.modifier) content
end
