open Forester_core

open struct
  module T = Types
  module P = Pure_html
  module H = Pure_html.HTML
end

let of_title_flags (flags : T.title_flags) =
  match flags with
  | {empty_when_untitled} ->
    `Assoc
      [("Empty-When-Untitled", `String (Bool.to_string empty_when_untitled))]

(* I am encoding these headers to JSON because that is what HTMX requires, but
   it would be more beautiful if we could directly use the header type*)
let of_section_flags (flags : T.section_flags) =
  match flags with
  | {
   hidden_when_empty;
   included_in_toc;
   header_shown;
   metadata_shown;
   numbered;
   expanded;
  } ->
    let to_header l t =
      match t with
      | Some v -> Some (l, `String (Bool.to_string v))
      | None -> None
    in
    let headers =
      [
        to_header "Hidden-When-Empty" hidden_when_empty;
        to_header "Included-In-Toc" included_in_toc;
        to_header "Header-Shown" header_shown;
        to_header "Metadata-Shown" metadata_shown;
        to_header "Numbered" numbered;
        to_header "Expanded" expanded;
      ]
    in
    `Assoc (List.filter_map Fun.id headers)

let of_content_target (target : T.content_target) =
  match target with
  | T.Full flags ->
    let (`Assoc flags) = of_section_flags flags in
    `Assoc (("Full", `String "true") :: flags)
  | T.Mainmatter -> `Assoc [("Mainmatter", `String "true")]
  | T.Title flags ->
    let (`Assoc flags) = of_title_flags flags in
    `Assoc (("Title", `String "true") :: flags)
  | T.Taxon -> `Assoc [("Taxon", `String "true")]
