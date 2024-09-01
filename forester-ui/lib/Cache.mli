open Forester_core
open Xml_tree

type hash = Irmin.Hash.SHA512.t

type hashed_article = hash Xml_tree.article

module Code:
sig
  type t = Forester_compiler.Code.tree
  val t : t Repr.ty
  val merge : t option Irmin.Merge.t
end

module Article: sig
  type t = hashed_article
  val t : t Repr.ty
  val merge : t option Irmin.Merge.t
end

module Content: sig
  type t = hash content_node list
  val t : t Repr.ty
  val merge : t option Irmin.Merge.t
end

module Content_store: sig
  type 'a t = 'a Irmin_fs_unix.Append_only (Irmin.Hash.SHA512) (Content).t
end

module Article_store: sig
  type t = Irmin_git_unix.FS.KV (Article).t
  type write_error
  module Contents:
  sig
    type t = hashed_article
    val t : t Repr.ty
    val merge : t option Irmin.Merge.t
  end
end

module Article_sync : sig 
end

module Code_store: sig
  type t = Irmin_fs_unix.KV.Make (Code).t
end

val reconstruct_article :
  [> Irmin__.Import.read] Content_store.t ->
  hash article ->
  content article option

val get_article :
  Addr.t ->
  Article_store.t ->
  [> Irmin.Perms.Read.t] Content_store.t ->
  content article option

val set_article :
  Article_store.t ->
  [> Irmin.Perms.Write.t] Content_store.t ->
  content article ->
  (unit, Article_store.write_error) result

val find_code :
  Code_store.t ->
  Addr.t ->
  Forester_compiler.Code.tree option

val setup_article_store :
  env:
  < clock: [> float Eio.Time.clock_ty] Eio.Resource.t;
  cwd: [> Eio.Fs.dir_ty] Eio.Path.t;
  .. > ->
  Article_store.t

val setup_content_store :
  env:
  < clock: [> float Eio.Time.clock_ty] Eio.Resource.t;
  cwd: [> Eio.Fs.dir_ty] Eio.Path.t;
  .. > ->
  Irmin__.Import.read Content_store.t

val setup_code_store :
  env:
  < clock: [> float Eio.Time.clock_ty] Eio.Resource.t;
  cwd: [> Eio.Fs.dir_ty] Eio.Path.t;
  .. > ->
  Code_store.t
