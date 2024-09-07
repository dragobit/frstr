open Forester_core
module X = Xml_tree

type node = X.content X.content_node
type nodes = X.content X.content_node list
type content = X.content

type resource = X.content X.resource
type link = X.content X.link
type img = X.img
type xml_elt = X.content X.xml_elt
type transclusion = X.content X.transclusion

type vertex = X.content X.vertex

type section = X.content X.section


val txt : string -> node
val p : nodes -> node
val ul : nodes -> node
val ol : nodes -> node
val li : nodes -> node
val em : nodes -> node
val strong : nodes -> node
val code : nodes -> node
val blockquote : nodes -> node
val pre : nodes -> node
val figure : nodes -> node
val figcaption : nodes -> node
val text : string -> node
val cdata : string -> node
val xml_elt : xml_elt -> node
val transclude : transclusion -> node
val contextual_number : Forester_core__.Base.iri -> node
val results_of_query :
  (vertex, Query.dbix) Query.expr ->
  node
val section : section -> node
val prim : Prim.t -> content -> node
val katex : math_mode -> content -> node
val tex_cs : TeX_cs.t -> node
val link : link -> node
val img : img -> node
val resource : resource -> node
val content : nodes -> content
