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
open Irmin_defs

val get_input_opt : addr -> Store.t -> Code.tree option


val update_inputs :
  Store.t -> Fs.dir_ty Path.t list -> (unit, Store.write_error list) result
val get_outputs :
  Irmin_defs.Store.t -> Xml_tree.content Xml_tree.article Addr_map.t

val completions : Irmin_defs.Store.t -> string list

val get_output_opt :
  addr -> Store.t -> Xml_tree.content Xml_tree.article option

val trees_to_reevaluate :
  Fs.dir_ty Path.t list -> Store.t -> Code.tree Addr_map.t

val trees_to_rerender : Fs.dir_ty Path.t list -> Store.t -> Addr_set.t

val save_articles :
  Xml_tree.content Xml_tree.article Addr_map.t -> Irmin_defs.Store.t -> unit

val inputs : Irmin_defs.Store.t -> Fs.dir_ty Path.t list -> Code.tree list

val update_outputs :
  Fs.dir_ty Path.t list ->
  Irmin_defs.Store.t ->
  env:Forester_frontend.Forest_reader.env ->
  Xml_tree.content Xml_tree.article Addr_map.t

val setup :
  env: < fs : [> Eio__.Fs.dir_ty ] Eio.Path.t;
         cwd : [> Eio.Fs.dir_ty ] Eio.Path.t;
         clock : [> float Eio.Time.clock_ty ] Eio.Resource.t;
        .. > ->
  Irmin_defs.Store.t
