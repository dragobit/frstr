open Forester_prelude
open Forester_core

module T = Xml_tree

module type S = sig
  val parse : 'a Repr.ty -> string -> ('a, [`Msg of string]) result
  val print : 'a Repr.ty -> 'a -> string
end

module Make (F: Forest.S) = struct

  module PT = Plain_text_client.Make(F)

  type item = {
    title: string option;
    taxon: string option;
    tags: string list;
    route: string option;
    source_path: string option;
    metas: (string * string) list;
  }
  [@@deriving irmin]

  let default_item ?title ?taxon ?(tags = []) ?route ?source_path ?(metas = []) () =
    {
      title;
      taxon;
      tags;
      route;
      metas;
      source_path;
    }

  let to_item ~dev (doc : T.content T.article) =
    let@ iri = Option.bind doc.frontmatter.iri in
    let@ iri = Option.bind doc.frontmatter.iri in
    (* let route = R.route iri in *)
    let title_string = String_util.sentence_case @@ PT.string_of_content @@ F.get_expanded_title doc.frontmatter in
    let title = title_string in
    let taxon = Option.map PT.string_of_content doc.frontmatter.taxon in
    let tags =
      begin
        let@ tag = List.filter_map @~ doc.frontmatter.tags in
        let@ content = Option.map @~ F.get_title_or_content_of_vertex ~modifier: Identity tag in
        (PT.string_of_content content)
      end
    in
    (* let route = `String route in *)
    let metas =
      let meta_string meta = String.trim @@ PT.string_of_content meta in
      let meta_assoc (s, meta) = (s, (meta_string meta)) in
      (List.map meta_assoc doc.frontmatter.metas)
    in
    let source_path = doc.frontmatter.source_path in
    Some (default_item ~title ?taxon ~tags ~metas ?source_path ())

  let render_trees ~(dev : bool) (trees : T.content T.article list) =
    Repr.(to_json_string (list item_t) (trees |> List.filter_map (to_item ~dev)))

  let render = Repr.to_json_string
  let parse = Repr.of_json_string
end
