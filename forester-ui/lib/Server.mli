open Common

type route = New | Build | Addr of Forester_core.addr | Query | Config

module Make:
  functor (_: Common.Params) -> sig
    val run :
      env: env ->
      port: int ->
      'a
  end
