open Forester_core

module X = Xml_tree

type hash = Digestif.SHA1.t (* = the default hash algorithm used by [Irmin_git_unix.FS.KV] *)
let hash_t = Digestif.SHA1.(Repr.(map string) of_raw_string to_raw_string)

type article = X.content Xml_tree.article
let article_t = X.article_t Xml_tree.content_t

module Store = Irmin_git_unix.FS.KV(struct
  type t = article
  let t = article_t

  let merge = Irmin.Merge.(option (idempotent t))
end)

type repo = Store.Repo.t

module Sync = Irmin.Sync.Make(Store)

let path_of_iri (iri : iri) =
  Iri.path iri
  |> function Absolute path | Relative path -> path

let date () = Int64.of_float (Unix.gettimeofday ())
