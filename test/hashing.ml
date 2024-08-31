open Forester_core
open Xml_tree
open Hash

let article : content article =
  {
    frontmatter = { empty_frontmatter with title = Content [Text "Titley title"] };
    mainmatter = Content [Text "hello"; Text "world"];
    backmatter = Content [Text "backmatter"]
  }

let replaced, map = replace_article article

let pp_map ppf (m : content Map.t) =
  Map.iter (fun k v -> Format.fprintf ppf "%d -> %a@\n" k pp_content v) m

let () =
  (* Format.printf "%a" (pp_article pp_content) article; *)
  Format.printf "%a\n\n" (pp_article Format.pp_print_int) replaced;
  Format.printf "%a" pp_map map
