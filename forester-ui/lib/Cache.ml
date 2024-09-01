open Forester_core
open Xml_tree

(* let hash_t = Irmin.Hash.SHA512.t *)
(* type hash = Digestif.SHA512.t *)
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

(* module Content_store = Irmin.Content_addressable.Make(Irmin_fs_unix.Append_only)(Irmin.Hash.SHA512)(Content) *)
module Git_store = Irmin_git.Content_addressable(Git_unix.Make(Digestif.SHA512))
module Content_store = Git_store.Make(Content)
module Article_store = Irmin_git_unix.FS.KV(Article)
module Article_sync = Irmin.Sync.Make(Article_store)
module Code_store = Irmin_fs_unix.KV.Make(Code)
(* module Sync = Irmin.Sync.Make(Content_store) *)

let info message = Irmin_fs_unix.info "%s" message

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

let (let*) = Option.bind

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

let rec hash_content
    : 'a Content_store.t ->
    content ->
    hash
  = fun store (Content content) ->
    let hashed_content =
      content_fold_right
        (
          fun node nodes ->
            let hashed_node = hash_node store node in
            hashed_node :: nodes
        )
        (Content content)
        []
    in
    Content_store.add store hashed_content

and hash_node
    : 'a Content_store.t ->
    content content_node ->
    hash content_node
  = fun store node ->
    match node with
    | Xml_elt{ name; attrs; content } ->
      let content = hash_content store content in
      Xml_elt { name; attrs; content = content }
    | Transclude{ href; target; modifier } ->
      let target = hash_target store target in
      Transclude { href; target; modifier }
    | Section{ frontmatter; mainmatter; flags } ->
      let fm = hash_frontmatter store frontmatter in
      let mm = hash_content store mainmatter in
      Section
        {
          frontmatter = fm;
          mainmatter = mm;
          flags
        }
    | Prim (p, c) ->
      let hashed_content = hash_content store c in
      Prim (p, hashed_content)
    | KaTeX (m, c) ->
      let hashed_content = hash_content store c in
      KaTeX (m, hashed_content)
    | Link{ href; content } ->
      let hashed_content = hash_content store content in
      Link { href; content = hashed_content }
    | Resource{ hash; content; sources } ->
      let hashed_content = hash_content store content in
      Resource { hash; sources; content = hashed_content }
    | Results_of_query q ->
      let hashed_query = hash_query store q in
      Results_of_query hashed_query
    | Text s -> Text s
    | CDATA s -> CDATA s
    | Contextual_number addr -> Contextual_number addr
    | TeX_cs c -> TeX_cs c
    | Img i -> Img i

and hash_vertex_expr
    : 'a Content_store.t ->
    (content vertex, int) Query.vertex_expr ->
    (hash vertex, int) Query.vertex_expr
  = fun store vx ->
    let open Query in
    match vx with
    | Vertex v -> Vertex (hash_vertex store v)
    | Var int -> Var int

and hash_query
    : 'a Content_store.t ->
    (content vertex, int) Query.expr ->
    (hash vertex, int) Query.expr
  = fun
      store
      query
    ->
    let open Query in
    match query with
    | Pred str -> Pred str
    | Rel (m, pol, rel, vexpr) ->
      let vexpr = hash_vertex_expr store vexpr in
      Rel (m, pol, rel, vexpr)
    | Isect qs -> Isect (List.map (fun q -> hash_query store q) qs)
    | Union qs -> Union (List.map (fun q -> hash_query store q) qs)
    | Complement q -> Complement (hash_query store q)
    | Union_fam (q, { body }) ->
      Union_fam (hash_query store q, { body = hash_query store body })
    | Isect_fam (q, { body }) ->
      Isect_fam (hash_query store q, { body = hash_query store body })

and hash_target
    : 'a Content_store.t ->
    content content_target ->
    hash content_target
  = fun store target ->
    match target with
    | Full (flags, overrides) ->
      Full (flags, hash_overrides store overrides)
    | Mainmatter -> Mainmatter
    | Title -> Title
    | Taxon -> Taxon

and hash_overrides
    : 'a Content_store.t ->
    content frontmatter_overrides ->
    hash frontmatter_overrides
  = fun store { title; taxon } ->
    let hashed_title =
      match title with
      | None -> None
      | Some content -> Some (hash_content store content)
    in
    let hashed_taxon =
      match taxon with
      | None -> None
      | Some None -> Some None
      | Some (Some (Iri iri)) -> Some (Some (Iri iri))
      | Some (Some (Vertex content)) -> Some (Some (Vertex (hash_content store content)))
    in
    { title = hashed_title; taxon = hashed_taxon }

and hash_frontmatter
    : 'a Content_store.t ->
    content frontmatter ->
    hash frontmatter
  = fun
      store
      ({
        title;
        metas;
        tags;
        taxon;
        attributions;
        _;
      } as fm)
    ->
    let hashed_title = hash_content store title in
    let hashed_metas = hash_metas store metas in
    let hashed_tags = List.map (fun tag -> hash_vertex store tag) tags in
    let hashed_taxon = Option.map (fun t -> hash_vertex store t) taxon in
    let hashed_attributions = List.map (fun a -> hash_attribution store a) attributions in
    {
      fm with
      title = hashed_title;
      metas = hashed_metas;
      tags = hashed_tags;
      taxon = hashed_taxon;
      attributions = hashed_attributions;
    }

and hash_vertex
    : 'a Content_store.t ->
    content vertex ->
    hash vertex
  = fun store v ->
    match v with
    | Iri iri -> Iri iri
    | Vertex content -> Vertex (hash_content store content)

and hash_attribution
    : 'a Content_store.t ->
    content attribution ->
    hash attribution
  = fun store { role; vertex } ->
    { role; vertex = hash_vertex store vertex; }

and hash_metas store (metas : (string * content) list) =
  let f = fun (hashed_metas) (key, content) ->
      let hash = hash_content store content in
      ((key, hash) :: hashed_metas)
  in
  List.fold_left f [] metas

and hash_article
    : 'a Content_store.t ->
    content article ->
    hash article
  = fun store { frontmatter; mainmatter; backmatter } ->
    let article =
      {
        frontmatter = hash_frontmatter store frontmatter;
        mainmatter = hash_content store mainmatter;
        backmatter = hash_content store backmatter;
      }
    in
    article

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
    | Transclude{ href; target; modifier } ->
      let* target = reconstruct_target store target in
      Some (Transclude { href; target; modifier })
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
    | Results_of_query query ->
      let* query = reconstruct_query store query in
      Some (Results_of_query query)
    | Text x -> Some (Text x)
    | CDATA x -> Some (CDATA x)
    | Contextual_number n -> Some (Contextual_number n)
    | TeX_cs x -> Some (TeX_cs x)
    | Img x -> Some (Img x)

and reconstruct_query
    (* TODO:*)
    : 'a Content_store.t ->
    (hash vertex, int) Query.expr ->
    (content vertex, int) Query.expr option
  = fun store query ->
    let open Query in
    match query with
    | Pred str -> Some (Pred str)
    | Rel (m, pol, rel, vexpr) ->
      let* vexpr = reconstruct_vertex_expr store vexpr in
      Some (Rel (m, pol, rel, vexpr))
    | Isect qs ->
      let* qs = traverse_opt (fun q -> reconstruct_query store q) qs in
      Some (Isect qs)
    | Union qs ->
      let* qs = traverse_opt (fun q -> reconstruct_query store q) qs in
      Some (Union qs)
    | Complement q ->
      let* q = reconstruct_query store q in
      Some (Complement q)
    | Union_fam (_, _) -> None
    | Isect_fam (_, _) -> None

and reconstruct_vertex_expr
    : 'a Content_store.t ->
    (hash vertex, Query.dbix) Query.vertex_expr ->
    (content vertex, Query.dbix) Query.vertex_expr option
  = fun store v ->
    let open Query in
    match v with
    | Vertex hash ->
      let* content = (reconstruct_vertex store hash) in
      Some (Vertex content)
    | Var ix -> Some (Var ix)

and reconstruct_vertex
    : 'a Content_store.t ->
    hash vertex ->
    content vertex option
  = fun store v ->
    match v with
    | Iri iri -> Some (Iri iri)
    | Vertex hash ->
      let* content = (reconstruct_content store hash) in
      Some (Vertex content)

and reconstruct_target
    : 'a Content_store.t ->
    hash content_target ->
    content content_target option
  = fun store target ->
    match target with
    | Full (flags, { title; taxon }) ->
      begin
        let taxon =
          match taxon with
          | None -> None
          | Some (None) -> Some None
          | Some (Some v) -> Some (reconstruct_vertex store v)
        in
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
        tags;
        taxon;
        attributions;
        _;
      } as fm)
    ->
    let* title = reconstruct_content store title in
    let* metas = reconstruct_metas store metas in
    let* tags = traverse_opt (fun hash -> reconstruct_vertex store hash) tags in
    let* taxon = Option.map (fun t -> reconstruct_vertex store t) taxon in
    let* attributions = traverse_opt (fun t -> reconstruct_attribution store t) attributions in
    Some { fm with title; metas; tags; taxon; attributions; }

and reconstruct_attribution
    : 'a Content_store.t ->
    hash attribution ->
    content attribution option
  = fun store { role; vertex } ->
    let* vertex = reconstruct_vertex store vertex in
    Some { role; vertex }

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
    : Addr.t ->
    Article_store.t ->
    'a Content_store.t ->
    content article option
  = fun addr articles contents ->
    match Article_store.find articles [Format.asprintf "%a" Addr.pp addr] with
    | Some hashed_article ->
      reconstruct_article contents hashed_article
    | None -> None

let set_article
    : Article_store.t ->
    'a Content_store.t ->
    content article ->
    (unit, Article_store.write_error) result
  = fun articles contents article ->
    let addr = article.frontmatter.iri in
    let hashed = hash_article contents article in
    Article_store.set
      ~info: (info "todo")
      articles
      [Format.asprintf "%a" Addr.pp addr]
      hashed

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
    Addr.t ->
    Code.t option
  = fun
      store
      addr
    ->
    Code_store.find store [Format.asprintf "%a" Addr.pp addr]

(* let migrate ~env dir content articles = *)

