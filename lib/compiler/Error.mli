open Forester_core
open Forester_parser

module T := Types

type t

val is_fatal : t -> bool

val any_fatal : t list -> bool

type latex_error
val tex_range : latex_error -> Range.t
val latex_error : range:Grace.Range.t -> string -> latex_error

val unlinked_attribution_warning :
  range:Range.t option -> T.attribution_role -> t
val broken_transclusion : T.transclusion -> t
val broken_link : T.(content link) -> t
val cant_eval_anonymous_tree : t
val failed_to_load_foreign_blob : string -> t
val failed_to_parse_foreign_blob : string -> t
val unknown_error : string -> t

val print : t -> unit
val config_error : string list Config_error.t -> t
val parse_error : Parse.error -> t
val io_error : Eio_util.IO_error.t -> t
val duplicate_tree : uri:URI.t -> t
val of_tex_error : latex_error -> t

val failed_to_add_edge : Vertex.t -> Vertex.t -> t
val failed_to_add_vertex : range:Grace.Range.t option -> URI.t -> t

val collect : (unit -> unit) -> t Seq.t
val yield : t -> unit
val yield_eval_error : Eval_error.t -> unit
val yield_expand_error : Expand_error.t -> unit

val render : t -> [`Type_error | `Config_error | `Parse_error] Diagnostic.t
val print_diagnostic :
  [`Type_error | `Config_error | `Parse_error] Diagnostic.t -> unit

val print_config_error : string list Config_error.t -> unit
