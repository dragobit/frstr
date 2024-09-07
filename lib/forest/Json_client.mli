open Forester_core
module T = Xml_tree
module type S =
  sig
    val pp_content_node :
      Format.formatter -> Forest.T.content Forest.T.content_node -> unit
    val pp_content : Format.formatter -> Forest.T.content -> unit
    val pp_article : Format.formatter -> Forest.T.content T.article -> unit

    val render_trees : dev: bool -> Xml_tree.content Xml_tree.article list -> string
  end

module Make : functor (_: sig val route : Iri.t -> string end) (_ : Forest.S) -> S

