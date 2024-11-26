module T = Forester_core.Types
module P = Pure_html
module H = P.HTML
module type S = sig
  val route : Forester_core.iri -> string
  val render_article : T.content T.article -> P.node
end
module type Params = sig val host : string val home : string option end
module Make: functor (_: Params) (_: Forest.S) () -> S
