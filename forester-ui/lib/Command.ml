open Forester_core

type t =
  | Quit
  | Edit of Addr.t
  | View of Addr.t
  | Json of Addr.t
  | Ui
  | Ls
  | Help
  | Nop
  | Update
  | New of string
[@@deriving show]

type error =
  | Unknown_command of string
  | Tree_not_found of Addr.t
  | Custom of string
[@@deriving show]
