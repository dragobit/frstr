open Base

(** {1 Unary relation symbols} *)

module Pred: sig
  type t = string
  val t : t Repr.ty
  val references : t
end

(** {1 Binary relation symbols} *)

module Rel: sig
  type t = string

  val t : t Repr.ty
  val links : t
  val transclusion : t
  val authors : t
  val contributors : t
  val tags : t
  val taxa : t
end

type pred = Pred.t
type rel = Rel.t

(** {1 Query modifiers} *)

(** Determines whether we are searching for edges into or out of the supplied vertex. *)
type polarity =
  | Incoming
  | Outgoing
[@@deriving show, repr]

(** Determines whether we are querying a relation or its reflexive-transitive closure. *)
type mode =
  | Edges
  | Paths
[@@deriving show, repr]

(** {1 Query expression} *)

(** De Bruijn indices for bound variables, counting outward from the innermost binder. *)
type dbix = int
[@@deriving show, repr]

(** An address expression can be concrete, or it can be a variable. *)
type ('vertex, 'var) vertex_expr =
  | Vertex of 'vertex
  | Var of 'var
[@@deriving show, repr]

(** Don't use the constructor/destructor unless you know what you are doing! *)
type 'a binder = { body: 'a }
[@@deriving repr]

type ('vertex, 'var) expr =
  | Pred of Pred.t
  | Rel of mode * polarity * Rel.t * ('vertex, 'var) vertex_expr
  | Isect of ('vertex, 'var) expr list
  | Union of ('vertex, 'var) expr list
  | Complement of ('vertex, 'var) expr
  | Union_fam of ('vertex, 'var) expr * ('vertex, 'var) expr binder
  | Isect_fam of ('vertex, 'var) expr * ('vertex, 'var) expr binder
[@@deriving show]

val expr_t : 'vertex Repr.t -> 'var Repr.t -> ('vertex, 'var) expr Repr.t

val pred : pred -> ('vertex, 'var) expr
val rel : mode -> polarity -> rel -> ('vertex, 'var) vertex_expr -> ('vertex, 'var) expr
val isect : ('vertex, 'var) expr list -> ('vertex, 'var) expr
val union : ('vertex, 'var) expr list -> ('vertex, 'var) expr
val complement : ('vertex, 'var) expr -> ('vertex, 'var) expr

(** A variable in 'locally nameless' representation is either free or bound. *)
type 'name lnvar =
  | F of 'name
  | B of dbix
[@@deriving show]

module type Name = sig
  type t
  val fresh : unit -> t
end

module Global_name: Name

module Locally_nameless (N: Name) : sig
  type 'vertex lnexpr = ('vertex, N.t lnvar) expr

  val distill : 'vertex lnexpr -> ('vertex, dbix) expr
  exception Distill of N.t

  val bind : N.t -> 'vertex lnexpr -> 'vertex lnexpr binder
  val union_fam : 'vertex lnexpr -> N.t -> 'vertex lnexpr -> 'vertex lnexpr
  val isect_fam : 'vertex lnexpr -> N.t -> 'vertex lnexpr -> 'vertex lnexpr

  val isect_fam_rel : 'vertex lnexpr -> mode -> polarity -> rel -> 'vertex lnexpr
  val union_fam_rel : 'vertex lnexpr -> mode -> polarity -> rel -> 'vertex lnexpr
end
