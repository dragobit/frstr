(* I would like to design the interface of this module so that it is harder to
   create expensive operations.

   The two major performance bottlenecks in forester are parsing and rendering.
   As long as the filesystem remains the primary method of storing trees, the
   caching done by this module won't really help with the first bottleneck. We
   will still need to parse a tree to check if the content has changed.

   Regarding the rendering bottleneck, the `trees_to_reevaluate` function
   provides us with a way to reevaluate a minimal set of trees. Once the
   hypermedia model is sufficiently developed, this module may provide the
   storage backend for the hypermedia server.
*)
open Forester_core
open Forester_compiler
open Eio
module Store = Irmin_defs
open Store
open Common

type status = Changed | Unchanged

val compare_status : status -> status -> Ppx_deriving_runtime.int

module Path_sequencer: sig
  module S: sig
    val yield : Fs.dir_ty Path.t -> unit
    val run : (unit -> unit) -> Fs.dir_ty Path.t Seq.t

    val register_printer :
      ([`Yield of Fs.dir_ty Path.t] -> string option) -> unit
  end

  val yield : Fs.dir_ty Path.t -> unit
  val run : (unit -> unit) -> Fs.dir_ty Path.t Seq.t

  val register_printer :
    ([`Yield of Fs.dir_ty Path.t] -> string option) -> unit

  val process_file : Fs.dir_ty Path.t -> unit
  val process_dir : Fs.dir_ty Path.t -> unit
  val scan_directories : Fs.dir_ty Path.t list -> Fs.dir_ty Path.t Seq.t
end

val process_file : Fs.dir_ty Path.t -> unit
val process_dir : Fs.dir_ty Path.t -> unit
val scan_directories : Fs.dir_ty Path.t list -> Fs.dir_ty Path.t Seq.t
val addr_of_fs_path : Fs.dir_ty Path.t -> addr
val addr_of_path_opt : string list -> addr option
val store_path_of_content : forest_content -> Store.Path.t
val pp_store_path : Format.formatter -> string list -> unit
val pp_path : [> Eio__.Fs.dir_ty] Eio.Path.t Fmt.t
val has_tree_changed : Code.tree -> Store.t -> status
val partition_by_status : (status * 'a) list -> 'a list * 'a list
val get_status : Fs.dir_ty Path.t -> Store.t -> status * Code.tree
val has_file_changed : Fs.dir_ty Path.t -> Store.t -> status
val set_input : Code.tree -> Store.t -> (unit, Store.write_error) result
val get_input : addr -> Store.t -> Code.tree
val get_input_opt : addr -> Store.t -> Code.tree option

val update_input :
  Fs.dir_ty Path.t -> Store.t -> (unit, Store.write_error) result

val update_inputs :
  Store.t -> Fs.dir_ty Path.t list -> (unit, Store.write_error list) result

val get_output : addr -> Store.t -> Xml_tree.content Xml_tree.article

val get_outputs :
  Irmin_defs.Store.t -> Xml_tree.content Xml_tree.article Addr_map.t

val completions : Irmin_defs.Store.t -> string list

val get_output_opt :
  addr -> Store.t -> Xml_tree.content Xml_tree.article option

val set_output :
  Xml_tree.content Xml_tree.article ->
  Store.t ->
  (unit, Store.write_error) result

val status : Fs.dir_ty Path.t list -> Store.t -> (status * Code.tree) list
val changed_trees : Code.tree list -> Store.t -> Code.tree list
val read_changed_trees : Fs.dir_ty Path.t list -> Store.t -> Code.tree list

val trees_to_reevaluate :
  Fs.dir_ty Path.t list -> Store.t -> Code.tree Addr_map.t

val trees_to_rerender : Fs.dir_ty Path.t list -> Store.t -> Addr_set.t

val set_output_map :
  Xml_tree.content Xml_tree.article Addr_map.t -> Irmin_defs.Store.t -> unit

val codes : Irmin_defs.Store.t -> Fs.dir_ty Path.t list -> Code.tree list

val setup :
  env: env ->
  Irmin_defs.Store.t
