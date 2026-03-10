open Forester_prelude

include Algaeff.Sequencer.Make (struct
  type t = error
end)
