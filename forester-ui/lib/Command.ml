open Forester_core

type t =
  | Quit
  | Edit of iri
  | View of iri
  | Json of iri
  | Ui
  | Ls
  | Help
  | Nop
  | Update
  | New of string
[@@deriving show]

(* TODO: make this error type useful. for now I am reporting all parse errors
   as Unknown_command. Not good
 *)

type error =
  | Unknown_command of string
  | Tree_not_found of iri
  | Custom of string
[@@deriving show]
