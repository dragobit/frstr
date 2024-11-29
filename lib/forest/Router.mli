type t =
    Fs of (Iri.t, Eio.Fs.dir_ty Eio.Path.t) Hashtbl.t
  | Text_document of (Iri.t, Lsp.Text_document.t) Hashtbl.t
  | Tree of (Iri.t, Forester_compiler.Code.tree) Hashtbl.t
val parse_document :
  Lsp.Text_document.t -> Forester_compiler.Code.tree option
val parse_path :
  [> Eio.Fs.dir_ty ] Eio.Path.t -> Forester_compiler.Code.tree option
val resolve_tree :
  host:string -> string -> t -> Forester_compiler.Code.tree option
val resolve_tree : t -> Iri.t -> Forester_compiler.Code.tree option
val resolve_iri : t -> Iri.t -> string option
val of_tree_dirs : host:string -> Eio.Fs.dir_ty Eio.Path.t list -> t

