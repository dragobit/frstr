(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_core
open Forester_compiler
open Forester_frontend

(** {1 The compiler frontend}*)

(** Forester source code is processed in three phases: 

    {!modules: Forester_compiler.Parse Forester_compiler.Expand Forester_compiler.Eval}

    When a text document is {{!Forester_lsp.Server.Handlers.Did_open}opened} or {{!Forester_lsp.Server.Handlers.Did_change}changed}, the language server parses, expands and evaluates the changed source, accumulating the diagnostics for each phase and finally publishing them to the client.
*)

(** {2 The forest type} *)

(**
    The ['tree forest] type wraps a hash table containing [tree]s, indexed by [Lsp.Uri.t]s, keeping track of the following additional information:

    {ul {- [Code.tree forest] stores the {{!type:Forester_frontend.Import_graph.t} import graph} and the errors that arose during parsing.}
        {- [Syn.tree forest] stores the {{!type:Forester_compiler.Expand.Env.t} environment} and the errors that arose during expansion.}
    }

*)
type _ forest

(** {2 Compilation phases}*)

(** [load ~env config] loads all trees contained in [config.trees] into a [Lsp.Text_document.t] {!type:forest}
*)
val load :
  env: Eio_unix.Stdenv.base ->
  Config.Forest_config.t ->
  Lsp.Text_document.t forest

(** [parse ~host config] parses all trees contained in [raw_forest] into a {{!type:Forester_compiler.Code.tree}[Code.tree]} {!type:forest}
*)
val parse :
  host: string ->
  Lsp.Text_document.t forest ->
  Forester_compiler.Code.tree forest

(** [reparse ~host doc forest] parses [doc] and amends the import graph in [forest].*)
val reparse
  : host: string ->
  Lsp.Text_document.t ->
  Code.tree forest ->
  Code.tree forest

(** [analyse forest] creates the import graph of [forest] by traversing the trees in [forest].

    @param resolver The hash table used to convert an {!type:Forester_core.iri} into a [Lsp.Uri.t]. If omitted, the function will compute a resolver from the hash table contained in [forest].

    @param uri [analyse ~uri forest] will only create the import graph visible from the tree at [uri]
*)
val analyse :
  host:string ->
  ?follow:[ `Deep of Lsp.Uri.t | `Shallow of Lsp.Uri.t ] ->
  Code.tree forest ->
  Import_graph.t

(** [expand ~host forest] will expand all unit paths in [forest], accumulating the diagnostics.

    @param follow If passed, the function will immediately analyse the dependency when encountering an {!constructor:Forester_compiler.Code.node.Import} node

    @param resolver The hash table used to convert an {!type:Forester_core.iri} into a [Lsp.Uri.t]. If omitted, the function will compute a resolver from the hash table contained in [forest].

    @param uri [expand ~uri forest] will only expand the unit paths in the tree at [uri]
*)
val expand :
  ?resolver: (Iri.t, Lsp.Uri.t) Hashtbl.t ->
  ?uri: Lsp.Uri.t ->
  host: string ->
  Code.tree forest ->
  Syn.t forest

val eval_all :
  host: string ->
  Syn.tree forest ->
  Eval.result forest

(** [eval ~host uri forest] evaulates the tree at [uri] in [forest]
*)
val eval :
  host: string ->
  Lsp.Uri.t ->
  Syn.tree forest ->
  Reporter.Message.t Asai.Diagnostic.t list * Eval.result option

(** {2 Using {{!type:forest}forests}}*)

(** [get uri forest] get the tree at [uri]
*)
val get : Lsp.Uri.t -> 'a forest -> 'a option

val get_result :
  Lsp.Uri.t ->
  'a forest ->
  ('a option * Reporter.Message.t Asai.Diagnostic.t list) option

val get_diagnostics :
  Lsp.Uri.t ->
  'a forest ->
  Reporter.Message.t Asai.Diagnostic.t list

(** [plant uri tree forest] sets the tree at [uri] to [tree].
*)
val plant : Lsp.Uri.t -> 'a -> 'a forest -> unit

(** [to_table forest] converts the forest into a hash table indexed by [Lsp.Uri.t]s *)
val to_table : 'a forest -> (Lsp.Uri.t, 'a) Hashtbl.t
val units : Syn.tree forest -> Expand.Env.t

val graph : Code.tree forest -> Import_graph.t

val plant_articles : Eval.result forest -> unit

val host : Forester_compiler.Code.tree forest -> string

(** A resolver is necessary since an [iri] strips the directory from the path. [make_resolver ~host forest] takes the keys in [forest], converts them to [iri]s and puts them in a hash table.*)
val make_resolver :
  host: string ->
  'a forest ->
  (Forester_core.iri, Lsp.Uri.t) Hashtbl.t

(** {1 Syntactic analysis}

    Functions for analysing parse trees.
*)

(** [contains ~position node] is true if [position] is contained in the range of [node]*)
val contains : position: Lsp.Types.Position.t -> 'a Range.located -> bool

(** [extract_addr node] attempts to extract a string from the node. It does not verify the validity of the address.
*)
val extract_addr :
  Code.node Range.located ->
  string option

(** Attempts to find the smallest located {{!type:Forester_compiler.Code.node}node} which contains [position]*)
val node_at :
  position: Lsp.Types.Position.t ->
  Code.t ->
  Code.node Range.located option

(** [addr_at ~position code] uses {!extract_addr} to extract an address from [position] in [code]
*)
val addr_at :
  position: Lsp.Types.Position.t ->
  Code.t ->
  string option

(** [flatten code] is a "flat" list of nodes. This function is underspecified and needs to be thought about more.*)
val flatten : Code.t -> Code.t

(** {1 State}*)

(** The type of global state used by the language server.*)
type server = {
  env: Forest_reader.env;
  config: Forester_frontend.Config.Forest_config.t;
  lsp_io: LspEio.io;
  should_shutdown: bool;
  documents: Lsp.Text_document.t forest;
  parsed: Forester_compiler.Code.tree forest;
  expanded: Forester_compiler.Syn.t forest;
}

module State:
sig
  val get : unit -> server
  val set : server -> unit
  val modify : (server -> server) -> unit
  val run : init: server -> (unit -> 'a) -> 'a

  val register_printer :
    ([`Get | `Set of server] -> string option) -> unit
end

val parse_from :
  [< `Eio_path of [> Eio.Fs.dir_ty] Eio.Path.t
  | `Iri of < fs: [> Eio.Fs.dir_ty] Eio.Path.t; .. > * iri
  | `Text_document of Lsp.Text_document.t
  | `String of string
  | `Uri of Lsp.Uri.t] ->
  (Code.t, Reporter.Message.t Asai.Diagnostic.t) result


(**/**)
module G: Forester_forest.Forest_graphs.S
module F: Forester_forest.Forest.S

module PT:
sig
  val string_of_content : Types.content -> string
  val pp_content : Format.formatter -> Types.content -> unit
end
