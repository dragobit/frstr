(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Forester_compiler

type t
type resolver =
  | Fs of (iri, Eio.Fs.dir_ty Eio.Path.t) Hashtbl.t
  | Text_document of (iri, Lsp.Text_document.t) Hashtbl.t
  | Tree of (iri, Code.tree) Hashtbl.t

val create : ?size: int -> unit -> t
val add_vertex : t -> string -> unit
val remove_vertex : t -> string -> unit
val add_edge : t -> string -> string -> unit
val transitive_reduction : ?reflexive: bool -> t -> t
val of_list : host: string -> Code.tree list -> t
val build : host: string -> ?tree: Forester_compiler.Code.tree -> resolver -> t
val topo_fold : (string -> 'a -> 'a) -> t -> 'a -> 'a
val dependents : t -> string -> string list
val dependencies : t -> string -> string list
val iter_edges : (string -> string -> unit) -> t -> unit
val nb_vertex : t -> int

val resolve_tree : resolver -> iri -> Code.tree option
