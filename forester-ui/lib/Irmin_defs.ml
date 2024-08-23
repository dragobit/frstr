open Forester_compiler
open Forester_core

(* https://github.com/mirage/irmin/issues/909 *)
(* https://github.com/ocaml/dune/blob/a3a5bfcecae994509b2cb5e283e9569956244785/doc/dev/cache.md *)
type ('a, 'b) content = Output of 'a | Input of 'b
type forest_content = (Xml_tree.content Xml_tree.article, Code.tree) content

module Content: Irmin.Contents.S with type t = forest_content = struct
  type t = forest_content

  let t : t Repr.ty =
    let open Repr in
    variant
      "forest_content"
      (
        fun artifact value ->
          function
          | Output x -> artifact x
          | Input x -> value x
      )
    |~ case1
      "Output"
      Xml_tree.(article_t content_t)
      (
        fun x ->
          Output x
      )
    |~ case1 "Input" Code.tree_t (fun x -> Input x)
    |> sealv

  let merge ~old: _ _a b = Irmin.Merge.ok b
  let merge = Irmin.Merge.(option (v t merge))
end

module Store = Irmin_fs_unix.KV.Make(Content)
module Store_info = Irmin_unix.Info(Store.Info)

let info message = Store_info.v "%s" message
