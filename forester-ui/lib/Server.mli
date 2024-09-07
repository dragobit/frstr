open Forester_forest
module X = Forester_core.Xml_tree

module Content_type:
sig
  type t = Json | Html | Forester
  val of_string : string -> (t, string) result
  val get : Http.Header.t -> (t, string) result
end

module type S = sig
  val run : env: Forester_frontend.Forester.env -> port: int -> 'a
  val docs : X.content X.article
end
module Make:
  functor (_: sig
    include Forest.S
    val config : Forester_frontend.Config.Forest_config.t
  end) -> S
