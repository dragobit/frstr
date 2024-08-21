open Forester_core

type t =
  | Quit
  | Edit of addr
  | View of addr
  | Json of addr
  | Ui
  | Ls
  | Help
  | Nop
  | Update
  | New of string
[@@deriving show]

type error =
  | Unknown_command of string
  | Tree_not_found of addr
  | Custom of string
[@@deriving show]
