open Forester_core
open Forester_compiler
open Forester_forest

type env = Eio_unix.Stdenv.base
type dir = Eio.Fs.dir_ty Eio.Path.t

module type S = sig
  val parse_trees_in_dirs :
    dev: bool ->
    ?ignore_malformed: bool ->
    Eio.Fs.dir_ty Eio.Path.t list ->
    Code.tree list

  val plant_forest_from_dirs :
    env: env ->
    host: string option ->
    dev: bool ->
    dir list ->
    (unit, [`Conflict of string
    | `Test_was of Database.Store.tree option
    | `Too_many_retries of int]) result

  val render_forest :
    env: env ->
    dev: bool ->
    host: string option ->
    home: string option ->
    stylesheet: string ->
    unit

  val copy_contents_of_dir :
    env: env ->
    dir ->
    unit

  val create_tree :
    env: env ->
    dest: dir ->
    prefix: string ->
    template: string option ->
    mode: [`Sequential | `Random] ->
    string

  val json_manifest :
    host: string option ->
    home: string option ->
    dev: bool ->
    string

  val complete :
    host: string option ->
    string ->
    (iri * string) Seq.t
end

module Make (_: sig val db : Database.repo end) : S
