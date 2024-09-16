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

(* these type definition with [@@deriving irmin] are only there for debug prints *)
type transclusion_error = [`Deleted of article
| `Updated of article * article
| `Original_article_lost of article
| `Unknown_article of string]
[@@deriving irmin]

type transcluded_result = (article, transclusion_error) result
[@@deriving irmin]

let get_article store X.{ href; _ } =
  Store.get store [Format.asprintf "%a" pp_iri href]

let date () = Int64.of_float (Unix.gettimeofday ())

let store_article t (article : X.content X.article) =
  match article.frontmatter.iri with
  | Some iri ->
    let href = Format.asprintf "%a" pp_iri iri in
    let message = Format.sprintf "Update %s" href in
    let info () = Store.Info.v ~author: "art-w" ~message (date ()) in
    Store.set t ~info [href] article
  | None -> Ok ()

module Make
  (I: sig val config : Irmin.config end)
  (Graphs: Forest_graphs.S)
= struct
  type t = Store.t
  type v = X.content X.article
  type error = Store.write_error
  let handle =
    let repo = Store.Repo.v I.config in
    Store.main repo

  let mem (iri : Iri.t) : bool =
    match Store.find handle [Format.asprintf "%a" pp_iri iri] with
    | None -> false
    | Some _ -> true

  let add content = store_article handle content
  let find_opt iri = Store.find handle [Format.asprintf "%a" pp_iri iri]
  let fold
      : (v -> 'acc -> 'acc) ->
      'acc ->
      'acc
    = fun f acc ->
      let contents = fun _ article acc ->
          match X.(article.frontmatter.iri) with
          | Some iri -> f article acc
          | None -> acc
      in
      Store.Tree.fold
        ~contents
        (Store.tree handle)
        acc
end
