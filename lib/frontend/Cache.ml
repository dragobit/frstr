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

module Sync = Irmin.Sync.Make(Store)

(* these type definition with [@@deriving irmin] are only there for debug prints *)
type transclusion_error = [`Deleted of article
| `Updated of article * article
| `Original_article_lost of article
| `Unknown_article of string]
[@@deriving irmin]

type transcluded_result = (article, transclusion_error) result
[@@deriving irmin]

let get_article repo branch X.{ href; hash; _ } =
  let expected_hash = Option.map Store.Hash.unsafe_of_raw_string hash in
  let article = Option.bind expected_hash (Store.Contents.of_key repo) in
  let href = Format.asprintf "%a" pp_iri href in
  let latest_hash = Store.hash branch [href] in
  match (article, latest_hash, expected_hash) with
  | Some article, Some latest, Some expected when expected = latest ->
    (* transcluded article is uptodate *)
    (Ok article)
  | Some article, None, _ ->
    (* we still have access to the originally transcluded article contents,
       but can inform the user that it was deleted in more recent versions *)
    (Error (`Deleted article))
  | Some old_article, Some latest_hash, _ ->
    (* inform the user that the article was updated since the transclusion *)
    let latest_article =
      Option.get @@ Store.Contents.of_key repo latest_hash
    in
    Error (`Updated (old_article, latest_article))
  | None, Some latest_hash, _ ->
    (* should not happen... indicates that the git history
       was rewritten + git gc was run to force-fully erase
       the previous article contents from existence *)
    let latest_article =
      Option.get @@ Store.Contents.of_key repo latest_hash
    in
    Error (`Original_article_lost latest_article)
  | None, None, _ ->
    (* should not happen either, either history rewrite like above
       or it might indicate that we are trying to transclude from
       an unknown remote *)
    Error (`Unknown_article href)

let date () = Int64.of_float (Unix.gettimeofday ())

let store_article t (article : X.content X.article) =
  match article.frontmatter.iri with
  | Some iri ->
    let href = Format.asprintf "%a" pp_iri iri in
    (* let () = Format.printf "Update %s" href in *)
    let message = Format.sprintf "Update %s" href in
    let info () = Store.Info.v ~author: "art-w" ~message (date ()) in
    Store.set_exn t ~info [href] article
  | None -> ()

open Forester_forest

module Make (I: sig val config : Irmin.config end) (Graphs: Forest_graphs.S) : Forest.Storage = struct
  type t = Store.t
  let handle =
    let repo = Store.Repo.v I.config in
    Store.of_branch repo "main"

  let mem store (iri : Iri.t) =
    match Store.find store [Format.asprintf "%a" Iri.pp iri] with
    | None -> false
    | Some _ -> true
  let add t _iri content = store_article t content
  let find_opt store iri = Store.find store [Format.asprintf "%a" Iri.pp iri]
end
