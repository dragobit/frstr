open Forester_forest

module type Params = sig
  include Forest.S

  val cache : Irmin_defs.Store.t
end
