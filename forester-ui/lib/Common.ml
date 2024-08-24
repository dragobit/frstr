open Forester_forest

module type Params = sig
  include Forest.S

  val config : Forester_frontend.Config.Forest_config.t
  val cache : Irmin_defs.Store.t
end
