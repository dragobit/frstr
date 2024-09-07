open Forester_core

module T = Xml_tree

module type Storage = sig
    type t
    val handle: t
    val mem: t -> Iri.t -> bool
    val add: t -> Iri.t -> T.content T.article -> unit
    val find_opt:  t -> Iri.t -> T.content T.article option
end

module Hashtbl_storage : Storage

module type S = sig
  val plant_article : T.content T.article -> unit
  val get_article : Iri.t -> T.content T.article option
  val get_expanded_title : ?scope: iri -> T.content T.frontmatter -> T.content
  val get_content_of_transclusion : T.content T.transclusion -> T.content
  val get_title_or_content_of_vertex : modifier: T.modifier -> T.content T.vertex -> T.content option
  val run_query : T.query -> Vertex_set.t
end

module Make (_: Storage) (_: Forest_graphs.S) : S
