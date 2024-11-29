(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_core
open Forester_compiler

(**/**)
module T = Types
(**/**)

(** {1 The compiler frontend}*)

(** Forester source code is processed in three phases:

    {!modules: Forester_compiler.Parse Forester_compiler.Expand Forester_compiler.Eval}

    When a text document is {{!Forester_lsp.Server.Handlers.Did_open}opened} or {{!Forester_lsp.Server.Handlers.Did_change}changed}, the language server parses, expands and evaluates the changed source, accumulating the diagnostics for each phase and finally publishing them to the client.
*)

(** {2 The forest type} *)

(**
    The ['tree forest] type wraps a hash table containing [tree]s, indexed by [Lsp.Uri.t]s, keeping track of the following additional information:

    {ul {- [Code.tree forest] stores the {{!type:Forester_forest.Forest_graph.t} import graph} and the errors that arose during parsing.}
        {- [Syn.tree forest] stores the {{!type:Forester_compiler.Expand.Env.t} environment} and the errors that arose during expansion.}
    }

*)
type _ forest

type state = {
  env: Eio_unix.Stdenv.base;
  config: Forester_forest.Config.Forest_config.t;
  foreign_paths: string list;
  units: Expand.Env.t;
  documents: Lsp.Text_document.t forest;
  router: Forester_forest.Router.t;
  parsed: Code.tree forest;
  expanded: Syn.t forest;
  resources: Types.content Types.resource forest;
  graphs: (module Forester_forest.Forest_graphs.S);
}

val to_legacy_forest : state -> (module Forester_forest.Forest.S)

val init : env:Eio_unix.Stdenv.base -> config:Forester_forest.Config.Forest_config.t -> state



(** {2 Compilation phases}*)

(** [load ~env config] loads all trees contained in [config.trees] into a [Lsp.Text_document.t] {!type:forest}
*)
val load :
  Eio.Fs.dir_ty Eio.Path.t list ->
  state ->
  state

(** [parse ~host config] parses all trees contained in [raw_forest] into a {{!type:Forester_compiler.Code.tree}[Code.tree]} {!type:forest}
*)
val parse : ?quit_on_error: bool -> state -> state

(** [reparse ~host doc forest] parses [doc] and amends the import graph in [forest].*)
(* val reparse : *)
(*   Lsp.Text_document.t -> *)
(*   state -> *)
(*   state *)

(** [analyse forest] creates the import graph of [forest] by traversing the trees in [forest].

    @param resolver The hash table used to convert an {!type:Forester_core.iri} into a [Lsp.Uri.t]. If omitted, the function will compute a resolver from the hash table contained in [forest].

    @param iri [analyse ~iri forest] will only create the import graph visible from the tree at [iri]
*)

val build_import_graph : state -> state

(** [expand  forest] will expand all unit paths in [forest], accumulating the diagnostics.

    @param follow If passed, the function will immediately analyse the dependency when encountering an {!constructor:Forester_compiler.Code.node.Import} node

    TODO: Remove this, no longer using lsp uris.

    @param resolver The hash table used to convert an {!type:Forester_core.iri} into a [Lsp.Uri.t]. If omitted, the function will compute a resolver from the hash table contained in [forest].

    @param iri [expand ~iri forest] will only expand the unit paths in the tree at [iri]
*)
val expand : ?quit_on_error: bool -> state -> state

(* val expand_graph : Forester_forest.Forest_graph.t -> Forester_forest.Router.t -> Syn.t forest *)

val eval_all : state -> state


(** {2 Using {{!type:forest}forests}}*)

(** [get uri forest] get the tree at [uri]
*)
val get : iri -> 'a forest -> 'a option

val get_result : iri -> 'a forest -> ('a option * Reporter.diagnostic list) option

val get_results : 'a forest -> (iri, 'a option * Reporter.Message.t Asai.Diagnostic.t list) Hashtbl.t

val get_diagnostics :
  iri ->
  'a forest ->
  Reporter.diagnostic list

(** [plant uri tree forest] sets the tree at [uri] to [tree].
*)
val plant : iri -> 'a -> 'a forest -> unit

(** [to_table forest] converts the forest into a hash table indexed by [Lsp.Uri.t]s *)
val to_table : 'a forest -> (iri, 'a) Hashtbl.t

val units : Syn.tree forest -> Expand.Env.t

(* val graph : Code.tree forest -> Import_graph.t *)

(* val plant_articles : Eval.result forest -> unit *)

(** A resolver is necessary since an [iri] strips the directory from the path. [make_resolver ~host forest] takes the keys in [forest], converts them to [iri]s and puts them in a hash table.*)
val make_resolver :
  Lsp.Text_document.t forest ->
  (Forester_core.iri, Lsp.Uri.t) Hashtbl.t

(**/**)

(* val parse_from : *)
(*   [< `Eio_path of [> Eio.Fs.dir_ty] Eio.Path.t *)
(*   (* | `Iri of < fs: [> Eio.Fs.dir_ty] Eio.Path.t; .. > * iri *) *)
(*   | `Text_document of Lsp.Text_document.t *)
(*   | `String of string ] -> *)
(*   (Code.t, Reporter.diagnostic) result *)

(* val resolver_of_tree_dirs : host: string -> Eio.Fs.dir_ty Eio.Path.t list -> Router.t *)


(* val expand_graph : host:string -> Forester_forest.Import_graph.t -> Router.t -> Syn.t forest *)
