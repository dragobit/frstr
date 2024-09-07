open Forester_prelude
open Forester_core

module T = Xml_tree
module X = Xml_forester

module type S = sig
  val pp_content_node : Format.formatter -> Xml_tree.content Xml_tree.content_node -> unit
  val pp_content : Format.formatter -> Xml_tree.content -> unit

  val pp_article : Format.formatter -> Xml_tree.content T.article-> unit
  val render_trees : dev: bool -> Xml_tree.content Xml_tree.article list -> string
end

module Make (R: sig val route : Iri.t -> string end) (F: Forest.S) = struct
  open Repr
  let pp_content_node fmt : T.content T.content_node -> unit = fun
    node -> Format.pp_print_string fmt (Repr.to_json_string (T.content_node_t T.content_t) node)

  let pp_content fmt = fun
    node -> Format.pp_print_string fmt (Repr.to_json_string T.content_t node)

  let string_of_content = Format.asprintf "%a" pp_content

  let pp_article fmt : T.content T.article -> unit = fun
    node -> Format.pp_print_string fmt (Repr.to_json_string (T.article_t T.content_t) node)


  let render_tree ~dev (doc : T.content T.article) =
    Format.asprintf "%a" pp_article

  let render_trees ~dev (doc : T.content T.article list) =
    Format.asprintf "%a" (Format.pp_print_list (pp_article)) doc

    (* let@ iri = Option.bind doc.frontmatter.iri in *)
    (* let route = R.route iri in *)
    (* let title_string = String_util.sentence_case @@ string_of_content @@ F.get_expanded_title doc.frontmatter in *)
    (* let title = `String title_string in *)
    (* let taxon = *)
    (*   match doc.frontmatter.taxon with *)
    (*   | None -> `Null *)
    (*   | Some vertex -> *)
    (*     match F.get_title_or_content_of_vertex ~modifier: Sentence_case vertex with *)
    (*     | None -> `Null *)
    (*     | Some content -> *)
    (*       `String (string_of_content content) *)
    (* in *)
    (* let tags = *)
    (*   `List *)
    (*     begin *)
    (*       let@ tag = List.filter_map @~ doc.frontmatter.tags in *)
    (*       let@ content = Option.map @~ F.get_title_or_content_of_vertex ~modifier: Identity tag in *)
    (*       `String (string_of_content content) *)
    (*     end *)
    (* in *)
    (* let route = `String route in *)
    (* let metas = *)
    (*   let meta_string meta = String.trim @@ string_of_content meta in *)
    (*   let meta_assoc (s, meta) = (s, `String (meta_string meta)) in *)
    (*   `Assoc (List.map meta_assoc doc.frontmatter.metas) *)
    (* in *)
    (* let path = *)
    (*   if dev then *)
    (*     match doc.frontmatter.source_path with *)
    (*     | Some p -> [("sourcePath", `String p)] *)
    (*     | None -> [] *)
    (*   else [] *)
    (* in *)
    (* (* TODO: filter out anonymous stuff *) *)
    (* Option.some @@ *)
    (*   let fm = *)
    (*     path @ *)
    (*       [ *)
    (*         ("title", title); *)
    (*         ("taxon", taxon); *)
    (*         ("tags", tags); *)
    (*         ("route", route); *)
    (*         ("metas", metas) *)
    (*       ] *)
    (*   in *)
    (*   (Iri.to_string iri, `Assoc fm) *)



end
