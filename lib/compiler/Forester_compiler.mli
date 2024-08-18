open Forester_core

(** {1 Source code and parsing} *)

(** The type of raw source expressions. *)
type code
val pp_code : Format.formatter -> code -> unit

(** The type of raw source trees. *)
type raw_tree = {
  source_path : string option;
  addr : string option;
  code : code
}

val parse_file : string -> (code, code * Reporter.diagnostic list) result
val parse_string : string -> (code, code * Reporter.diagnostic list) result

(** Fold a list of trees in topological order based on {i import} expressions. *)
val topo_fold_raw_trees : (addr -> 'a -> 'a) -> raw_tree list -> 'a -> 'a


(** {1 Syntax and expansion} *)

(** The type of resolved trees in core language. *)
type syn_tree

(** A {i unit environment} maps code units to their exports. *)
type unit_env

(** The empty unit environment. *)
val empty_unit_env : unit_env

(** Expanding a tree with respect to a given unit environment produces an extended unit environment. *)
val expand_tree : unit_env -> raw_tree -> unit_env * syn_tree

(** {1 Evaluation} *)

module T := Xml_tree

type job =
  | LaTeX_to_svg of {
      hash : string;
      source : string;
      content : svg:string -> T.content
    }

type eval_result = {
  main : T.content T.article;
  (** The article denoted by the evaluated tree. *)

  side : T.content T.article list;
  (** Articles corresponding to any subtrees emitted duringe evaluation. *)

  jobs : job list
  (** Any jobs to be executed. *)
}

val eval_tree :
  addr:addr ->
  source_path: string option
  -> syn_tree
  -> eval_result
