type env
val init_env : env
val expand_tree : env -> Code.tree -> env * Syn.tree

module Builtins :
sig
  module Transclude :
  sig
    val title_sym : Symbol.t
    val taxon_sym : Symbol.t
    val expanded_sym : Symbol.t
    val show_heading_sym : Symbol.t
    val show_metadata_sym : Symbol.t
    val toc_sym : Symbol.t
    val numbered_sym : Symbol.t
  end
end
