open Forester_core
open Xml_tree

type hash = Irmin.Hash.SHA512.t
let hash_t = Irmin.Hash.SHA512.t

type hashed_article = hash Xml_tree.article

module Content: Irmin.Contents.S with type t = hash content_node list = struct
  type t = hash content_node list

  let t : t Repr.ty = Repr.list (content_node_t Irmin.Hash.SHA512.t)

  let merge ~old: _ _a b = Irmin.Merge.ok b
  let merge = Irmin.Merge.(option (v t merge))
end

module Article: Irmin.Contents.S with type t = hashed_article = struct
  type t = hashed_article

  let t : t Repr.ty = Xml_tree.article_t hash_t

  let merge ~old: _ _a b = Irmin.Merge.ok b
  let merge = Irmin.Merge.(option (v t merge))
end

module Code: Irmin.Contents.S with type t = Forester_compiler.Code.tree = struct
  type t = Forester_compiler.Code.tree

  let t : t Repr.ty = Forester_compiler.Code.tree_t

  let merge ~old: _ _a b = Irmin.Merge.ok b
  let merge = Irmin.Merge.(option (v t merge))
end

module Content_store = Irmin.Content_addressable.Make(Irmin_fs_unix.Append_only)(Irmin.Hash.SHA512)(Content)

module Article_store = Irmin_fs_unix.KV.Make(Article)
module Code_store = Irmin_fs_unix.KV.Make(Code)

let content_fold_right
    : ('a content_node -> 'acc -> 'acc) ->
    content ->
    'acc ->
    'acc
  = fun
      f
      (Content t)
      acc
    ->
    List.fold_right f t acc

let rec replace_content : 'a Content_store.t -> content -> hash = fun store (Content content) ->
    let hashed_content =
      content_fold_right
        (
          fun node nodes ->
            let hashed_node = replace_node store node in
            hashed_node :: nodes
        )
        (Content content)
        []
    in
    Content_store.add store hashed_content

and replace_node
    : 'a Content_store.t ->
    content content_node ->
    hash content_node
  =
  (* TODO: return map of hashes!*)
  fun store node ->
    let emptied_node =
      match node with
      | Xml_elt{ name; attrs; content } ->
        let content = replace_content store content in
        Xml_elt { name; attrs; content = content }
      | Transclude{ addr; target; modifier } ->
        let target = replace_target store target in
        Transclude { addr; target; modifier }
      | Section{ frontmatter; mainmatter; flags } ->
        let fm = replace_frontmatter store frontmatter in
        let mm = replace_content store mainmatter in
        Section
          {
            frontmatter = fm;
            mainmatter = mm;
            flags
          }
      | Prim (p, c) ->
        let replaced_content = replace_content store c in
        Prim (p, replaced_content)
      | KaTeX (m, c) ->
        let replaced_content = replace_content store c in
        KaTeX (m, replaced_content)
      | Link{ href; content } ->
        let replaced_content = replace_content store content in
        Link { href; content = replaced_content }
      | Resource{ hash; content; sources } ->
        let replaced_content = replace_content store content in
        Resource { hash; sources; content = replaced_content }
      | Text s -> Text s
      | CDATA s -> CDATA s
      | Contextual_number addr -> Contextual_number addr
      | Results_of_query q -> Results_of_query q
      | TeX_cs c -> TeX_cs c
      | Img i -> Img i
    in
    emptied_node

and replace_target
    : 'a Content_store.t -> content content_target -> hash content_target
  = fun store target ->
    match target with
    | Full (flags, overrides) ->
      Full (flags, replace_overrides store overrides)
    | Mainmatter -> Mainmatter
    | Title -> Title
    | Taxon -> Taxon

and replace_overrides
    : 'a Content_store.t ->
    content frontmatter_overrides ->
    hash frontmatter_overrides
  = fun store { title; taxon } ->
    let replaced_title =
      match title with
      | None -> None
      | Some content -> Some (replace_content store content)
    in
    { title = replaced_title; taxon }

and replace_frontmatter
    : 'a Content_store.t ->
    content frontmatter ->
    hash frontmatter
  = fun
      store
      ({
        title;
        metas;
        _;
      } as fm)
    ->
    let title_hash = replace_content store title in
    let meta_hash = replace_metas store metas in
    {
      fm with
      title = title_hash;
      metas = meta_hash;
    }

and replace_metas store (metas : (string * content) list) =
  let f = fun (replaced_metas) (key, content) ->
      let hash = replace_content store content in
      ((key, hash) :: replaced_metas)
  in
  List.fold_left f [] metas

and replace_article
    : 'a Content_store.t ->
    content article ->
    hash article
  = fun store { frontmatter; mainmatter; backmatter } ->
    let article =
      {
        frontmatter = replace_frontmatter store frontmatter;
        mainmatter = replace_content store mainmatter;
        backmatter = replace_content store backmatter;
      }
    in
    article

let info message = Irmin_fs_unix.info "%s" message

let (let*) o f =
  match o with
  | None -> None
  | Some x -> f x

let rec traverse_opt f l =
  match l with
  | [] -> Some []
  | x :: xs ->
    let xs' = traverse_opt f xs in
    match xs' with
    | Some tail ->
      begin
        match f x with
        | Some meta -> Some (meta :: tail)
        | None -> None
      end
    | None -> None

let rec reconstruct_content
    : 'a Content_store.t ->
    Content_store.key ->
    content option
  = fun store hash ->
    match Content_store.find store hash with
    | Some content ->
      let nodes = traverse_opt (fun node -> reconstruct_node store node) content in
      begin
        match nodes with
        | Some nodes -> Some (Content nodes)
        | None -> None
      end
    | None -> None

and reconstruct_node
    : 'a Content_store.t ->
    hash content_node ->
    content content_node option
  = fun store node ->
    match node with
    | Xml_elt{ name; attrs; content } ->
      let* content = reconstruct_content store content in
      Some (Xml_elt { name; attrs; content })
    | Transclude{ addr; target; modifier } ->
      let* target = reconstruct_target store target in
      Some (Transclude { addr; target; modifier })
    | Section{ frontmatter; mainmatter; flags } ->
      let* frontmatter = reconstruct_frontmatter store frontmatter in
      let* mainmatter = reconstruct_content store mainmatter in
      Some (Section { frontmatter; mainmatter; flags })
    | Link{ href; content } ->
      let* content = reconstruct_content store content in
      Some (Link { href; content })
    | Resource{ hash; content; sources } ->
      let* content = reconstruct_content store content in
      Some (Resource { hash; content; sources })
    | Prim (p, hash) ->
      let* content = reconstruct_content store hash in
      Some (Prim (p, content))
    | KaTeX (m, hash) ->
      let* content = reconstruct_content store hash in
      Some (KaTeX (m, content))
    | Text x -> Some (Text x)
    | CDATA x -> Some (CDATA x)
    | Contextual_number n -> Some (Contextual_number n)
    | Results_of_query q -> Some (Results_of_query q)
    | TeX_cs x -> Some (TeX_cs x)
    | Img x -> Some (Img x)

and reconstruct_target
    : 'a Content_store.t ->
    hash content_target ->
    content content_target option
  = fun store target ->
    match target with
    | Full (flags, { title; taxon }) ->
      begin
        match title with
        | Some title ->
          let title = reconstruct_content store title in
          Some (Full (flags, { title; taxon }))
        | None -> Some (Full (flags, { title = None; taxon }))
      end
    | Mainmatter -> Some Mainmatter
    | Title -> Some Title
    | Taxon -> Some Taxon

and reconstruct_frontmatter
    : 'a Content_store.t ->
    hash frontmatter ->
    content frontmatter option
  = fun
      store
      ({
        title;
        metas;
        _;
      } as fm)
    ->
    let* title = reconstruct_content store title in
    let* metas = reconstruct_metas store metas in
    Some { fm with title; metas; }

and reconstruct_metas
    : 'a Content_store.t ->
    (string * Content_store.key) list ->
    (string * content) list option
  = fun
      store
      metas
    ->
    let f = fun (string, hash) ->
        match reconstruct_content store hash with
        | Some c -> Some (string, c)
        | None -> None
    in
    traverse_opt f metas

let reconstruct_frontmatter
    : 'a Content_store.t ->
    (Content_store.key) frontmatter ->
    content frontmatter option
  = fun
      store
      ({ title; metas; _ } as fm)
    ->
    let* title = reconstruct_content store title in
    let* metas = reconstruct_metas store metas in
    Some { fm with title; metas; }

let reconstruct_article
    : 'a Content_store.t ->
    (Content_store.key) article ->
    content article option
  = fun store { frontmatter; mainmatter; backmatter } ->
    let* fm = reconstruct_frontmatter store frontmatter in
    let* mm = reconstruct_content store mainmatter in
    let* bm = reconstruct_content store backmatter in
    Some
      {
        frontmatter = fm;
        mainmatter = mm;
        backmatter = bm;
      }

let get_article
    : addr ->
    Article_store.t ->
    'a Content_store.t ->
    content article option
  = fun addr articles contents ->
    match Article_store.find articles [Format.asprintf "%a" pp_addr addr] with
    | Some hashed_article ->
      reconstruct_article contents hashed_article
    | None -> None

let set_article
    : Article_store.t ->
    'a Content_store.t ->
    content article ->
    (unit, Article_store.write_error) result
  = fun articles contents article ->
    let addr = article.frontmatter.addr in
    let replaced = replace_article contents article in
    Article_store.set
      ~info: (info "todo")
      articles
      [Format.asprintf "%a" pp_addr addr]
      replaced

let setup_article_store ~env =
  let cache_path = Eio.Path.(env#cwd / ".forester/articles") in
  let clock = Eio.Stdenv.clock env in
  let cache_config = Irmin_fs_unix.conf ~path: cache_path ~clock in
  let repo = Article_store.Backend.Repo.v cache_config in
  Article_store.main repo

let setup_content_store ~env =
  let cache_path = Eio.Path.(env#cwd / ".forester/content") in
  let clock = Eio.Stdenv.clock env in
  let cache_config = Irmin_fs_unix.conf ~path: cache_path ~clock in
  Content_store.v cache_config

let setup_code_store ~env =
  let cache_path = Eio.Path.(env#cwd / ".forester/code") in
  let clock = Eio.Stdenv.clock env in
  let cache_config = Irmin_fs_unix.conf ~path: cache_path ~clock in
  let repo = Code_store.Backend.Repo.v cache_config in
  Code_store.main repo

let find_code
    : Code_store.t ->
    addr ->
    Code.t option
  = fun
      store
      addr
    ->
    Code_store.find store [Format.asprintf "%a" pp_addr addr]
