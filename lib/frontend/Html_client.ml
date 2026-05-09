(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Forester_compiler
open Forester_xml_names
open State.Syntax
open Templates
open Combinators

open struct
  module T = Types
  module PT = Plain_text_client
  module P = Pure_html
  module X = Xml_forester
  module H = P.HTML
  module Hx = P.Hx

  type query = (string, T.content T.vertex) Forester_core.Datalog_expr.query
  [@@deriving repr]
end

type 'a control =
  | Transclusion : T.transclusion -> T.transclusion control
  | Link : T.(content link) -> T.(content link) control
  | Query : query -> query control

type 'a client = 'a control -> P.node

type env = {
  forest: State.t;
  scope: URI.t option;
  loops: Loop_detection.t;
  xmlns: Xmlns.t;
  in_backmatter: bool;
  mode: mode;
}

let htmx_router : type a. a control -> string * Yojson.Safe.t = function
  | Transclusion {target; href; range = _} ->
    ( Routes.sprintf Router.(trees ()) URI.(path_string href),
      Headers.of_content_target target )
  | Link {href; _} ->
    (Routes.sprintf Router.(trees ()) URI.(path_string href), `Assoc [])
  | Query _ -> (Routes.sprintf Router.(query ()), `Assoc [])

let generate_id (frontmatter : T.(content frontmatter)) =
  let id = Hashtbl.hash frontmatter in
  Format.asprintf "id%i" id

let is_set_to test bopt = match bopt with None -> false | Some b -> b = test

let get_meta (frontmatter : T.content T.frontmatter) meta =
  List.find_map
    (fun (m, v) -> if m = meta then Some v else None)
    frontmatter.metas

(* test if the Home navbar be rendered*)
let is_home ~env uri =
  match uri with
  | None -> false
  | Some uri -> URI.equal (Config.home_uri env.forest.config) uri

let is_toc_node node =
  match node with
  | T.Transclude {target = Full _ | Mainmatter; _} -> true
  | T.Section _ -> true
  | _ -> false

let should_render_toc T.{mainmatter = Content mainmatter; _} =
  List.length @@ List.filter is_toc_node mainmatter > 0
  && List.exists
       (fun n ->
         match n with
         | T.Transclude
             {target = Full {included_in_toc = Some true | None; _}; _} ->
           true
         | _ -> false)
       mainmatter

(* FIXME: Handle the case when users deploy forests to subdirectories *)
(* Also clean this up, its ugly*)
let route ~env uri =
  let is_local = URI.host uri = URI.host env.forest.config.url in
  let is_docs = URI.host uri = Some "docs" in
  if is_local then Format.asprintf "%sindex.html" (URI.path_string uri)
  else if is_docs then
    Format.asprintf "/foreign/docs%sindex.html" (URI.path_string uri)
  else Format.asprintf "%a" URI.pp uri

let verify_local_link ~env (link : _ T.link) =
  match env.forest.@{link.href} with
  | None -> error @@ `Broken_link link
  | Some _ -> ok ()

let render_date ~env (date : Human_datetime.t) =
  let href_attr =
    let str =
      Format.asprintf "%a" Human_datetime.pp (Human_datetime.drop_time date)
    in
    let uri = URI.named_uri ~base:env.forest.config.url str in
    match State.get_article ~forest:env.forest uri with
    | None -> None
    | Some _ -> Some (H.href "%s" @@ route ~env uri)
  in
  let year = P.txt "%i" (Human_datetime.year date) in
  let month =
    match Human_datetime.month date with
    | None -> None
    | Some i -> (
      match i with
      | 1 -> Some (P.txt "January")
      | 2 -> Some (P.txt "February")
      | 3 -> Some (P.txt "March")
      | 4 -> Some (P.txt "April")
      | 5 -> Some (P.txt "May")
      | 6 -> Some (P.txt "June")
      | 7 -> Some (P.txt "July")
      | 8 -> Some (P.txt "August")
      | 9 -> Some (P.txt "September")
      | 10 -> Some (P.txt "October")
      | 11 -> Some (P.txt "November")
      | 12 -> Some (P.txt "December")
      | _ -> assert false)
  in
  let day =
    match Human_datetime.day date with
    | None -> H.null []
    | Some i -> P.txt "%i" i
  in
  let content =
    [
      optional month Fun.id;
      (if Option.is_some month then P.txt " " else H.null []);
      day;
      (if Option.is_some month then P.txt ", " else H.null []);
      year;
    ]
  in
  H.li
    [H.class_ "meta-item"]
    (match href_attr with
    | None -> content
    | Some href -> [H.a [H.class_ "link local"; href] content])

let render_dates ~env = List.map (render_date ~env)

let render_xml_qname qname =
  match qname.prefix with
  | "" -> qname.uname
  (* The browser does not render elements when they are denoted like <html:p> *)
  | "html" -> qname.uname
  | _ -> Format.sprintf "%s:%s" qname.prefix qname.uname

let render_xml_attr ~env T.{key; value} =
  let str_value = PT.string_of_content ~forest:env.forest value in
  P.string_attr (render_xml_qname key) "%s" str_value

let render_xmlns_prefix ({prefix; xmlns} : Forester_xml_names.xmlns_attr) =
  let attr = match prefix with "" -> "xmlns" | _ -> "xmlns:" ^ prefix in
  P.string_attr attr "%s" xmlns

let rec render_control : type a. env:env -> a client =
  let htmx : type a. env:env -> a client =
   fun ~env -> function
     | Transclusion {href; target; range = _} as t ->
       let headers =
         Yojson.Safe.to_string @@ Headers.of_content_target target
       in
       let route, _ = htmx_router t in
       H.span
         [
           Hx.get "%s" route;
           Hx.trigger "load";
           Hx.target "this";
           Hx.swap "outerHTML";
           Hx.headers "%s" headers;
         ]
         [P.txt "transclusion: %s" (Format.asprintf "%a" URI.pp href)]
     | Link {href; content; range = _} ->
       let is_local = URI.host href = URI.host env.forest.config.url in
       let href =
         if is_local then
           H.href "%s" (Routes.sprintf Router.(trees ()) URI.(path_string href))
         else H.href "%s" (Format.asprintf "%a" URI.pp href)
       in
       H.span
         [
           (if is_local then H.class_ "link local" else H.class_ "link external");
         ]
         [H.a [href] @@ render_content ~env content]
     | Query q ->
       H.span
         [
           Hx.get "/query";
           Hx.trigger "load";
           Hx.swap "outerHTML";
           Hx.target "this";
           Hx.vals "%s" Repr.(to_json_string ~minify:true query_t q);
         ]
         []
  and html : type a. env:env -> a client =
   fun ~env -> function
     | Transclusion t -> begin
       match State.get_content_of_transclusion ~forest:env.forest t with
       | None ->
         Error.(yield @@ broken_transclusion t);
         H.null
           [
             P.txt "failed to render transclusion %s"
               Format.(asprintf "%a" URI.pp t.href);
           ]
       | Some content -> H.null @@ render_content ~env content
     end
     | Link link -> begin
       match render_link ~env link with
       | Ok node -> node
       | Error (node, `Broken_link link) ->
         Error.(yield @@ broken_link link);
         node
     end
     | Query q -> H.null @@ render_query_result ~env q
  in
  fun ~env -> match env.mode with Static -> html ~env | Dynamic -> htmx ~env

and default_env ~forest =
  {
    forest;
    scope = None;
    loops = Loop_detection.empty;
    xmlns =
      Xmlns.init
        ~reserved:[{prefix = ""; xmlns = "http://www.w3.org/1999/xhtml"}];
    in_backmatter = false;
    mode = Static;
  }

and dynamic_env ~forest = {(default_env ~forest) with mode = Dynamic}

and render_content ~env (Content content : T.content) : P.node list =
  match content with
  | T.Text txt0 :: T.Text txt1 :: content ->
    render_content ~env @@ Content (T.Text (txt0 ^ txt1) :: content)
  | node :: content ->
    let xs = render_content_node ~env node in
    let ys = render_content ~env (Content content) in
    xs @ ys
  | [] -> []

and render_content_node ~env (node : _ T.content_node) : P.node list =
  match node with
  | Text str -> [P.txt "%s" str]
  | CDATA str ->
    (* TODO: Properly handle this. Not printing CDATA because this only works for XML content type*)
    [P.txt ~raw:true "%s" str]
  | Uri uri -> [P.txt "%s" (URI.to_string uri)]
  | Xml_elt elt ->
    let name = render_xml_qname elt.name in
    let xmlns_attrs = Xmlns.xmlns_attrs_for_elt elt env.xmlns in
    let env = {env with xmlns = Xmlns.extend xmlns_attrs env.xmlns} in
    let content = render_content ~env elt.content in
    [
      P.std_tag name
        (List.map render_xmlns_prefix xmlns_attrs
        @ List.map (render_xml_attr ~env) elt.attrs)
        content;
    ]
  | Route_of_uri uri -> [P.txt "%s" (route ~env uri)]
  | Contextual_number uri ->
    let custom_number =
      let@ resource = Option.bind @@ env.forest.@{uri} in
      match resource with
      | T.Article article -> article.frontmatter.number
      | _ -> None
    in
    begin match custom_number with
    | None -> [render_display_uri ~env (Some uri)]
    | Some num -> [P.txt "%s" num]
    end
  | KaTeX (_, content) -> [P.HTML.code [] @@ render_content ~env content]
  | Artefact artefact -> render_content ~env @@ artefact.content
  | Section section -> [render_section ~env section]
  | Transclude t -> [render_control ~env (Transclusion t)]
  | Link link -> [render_control ~env (Link link)]
  | Results_of_datalog_query q -> [render_control ~env (Query q)]
  | Datalog_script _ -> []

and render_query_result ~env q =
  let to_section =
    T.article_to_section
      ~flags:
        {
          T.default_section_flags with
          expanded = Some false;
          numbered = Some false;
          included_in_toc = Some false;
          metadata_shown = Some true;
        }
  in
  let results = Forest.run_datalog_query env.forest.graphs q in
  let@ article =
    List.map @~ Forest_util.get_sorted_articles ~forest:env.forest results
  in
  render_section ~env @@ to_section article

and render_link ~env (link : T.content T.link) =
  let is_local = URI.host link.href = URI.host env.forest.config.url in
  let href, error =
    if is_local then begin
      match verify_local_link ~env link with
      | Ok () -> (H.href "%sindex.html" (URI.path_string link.href), None)
      | Error err ->
        (H.href "%sindex.html" (URI.path_string link.href), Some err)
    end
    else (H.href "%s" (Format.asprintf "%a" URI.pp link.href), None)
  in
  let link =
    H.span
      [(if is_local then H.class_ "link local" else H.class_ "link external")]
      [H.a [href] @@ render_content ~env link.content]
  in
  match error with None -> ok link | Some error -> Error (link, error)

and _render_section_for_atom_client ~env (section : T.content T.section) :
    P.node list =
  let env = {env with scope = section.frontmatter.uri} in
  [
    H.section []
      [
        begin match section.frontmatter.title with
        | None -> H.null []
        | Some title -> H.header [] [H.h1 [] @@ render_content ~env title]
        end;
        begin if
          Loop_detection.have_seen_uri_opt section.frontmatter.uri env.loops
        then P.txt "Transclusion loop detected, rendering stopped."
        else
          H.null
          @@ render_content
               ~env:
                 {
                   env with
                   loops =
                     Loop_detection.add_seen_uri_opt section.frontmatter.uri
                       env.loops;
                 }
               section.mainmatter
        end;
      ];
  ]

and default_meta_item ~env frontmatter meta =
  optional (get_meta frontmatter meta) (fun content ->
      H.li [H.class_ "meta-item"] (render_content ~env content))

and render_attribution_vertex ~env (attribution : T.(content attribution)) =
  match attribution.vertex with
  | T.Content_vertex content -> H.null (render_content ~env content)
  | T.Uri_vertex href -> begin
    let content =
      T.Content
        [
          T.Transclude
            {href; target = Title {empty_when_untitled = false}; range = None};
        ]
    in
    match render_link ~env T.{href; content; range = attribution.range} with
    | Ok node -> node
    | Error (node, error) -> begin
      match error with
      | `Broken_link {range; _} ->
        Error.(yield @@ unlinked_attribution_warning ~range attribution.role);
        node
    end
  end

and render_authors ~env (frontmatter : T.(content frontmatter)) =
  let authors, contributors =
    List.partition_map (function T.({role; _} as v) ->
        (match role with Author -> Left v | Contributor -> Right v))
    @@ Forest_util.collect_attributions env.forest frontmatter.uri
         frontmatter.attributions
  in
  let authors =
    List_util.intersperse (P.txt ", ")
    @@ List.map (fun author -> render_attribution_vertex ~env author) authors
  in
  let leading_comma =
    if List.length authors > 0 && List.length contributors > 0 then P.txt ", "
    else H.null []
  in
  let contributors =
    if List.length contributors >= 1 then
      P.txt "with contributions from "
      :: (List_util.intersperse (P.txt ", ")
         @@ List.map
              (fun contributor -> render_attribution_vertex ~env contributor)
              contributors)
    else []
  in
  H.li
    [H.class_ "meta-item"]
    [H.address [H.class_ "author"] (authors @ (leading_comma :: contributors))]

and render_position ~env frontmatter =
  default_meta_item ~env frontmatter "position"

and render_institution ~env frontmatter =
  default_meta_item ~env frontmatter "institution"

and render_venue ~env frontmatter = default_meta_item ~env frontmatter "venue"

and render_source ~env frontmatter = default_meta_item ~env frontmatter "source"

and render_doi ~env frontmatter =
  optional (get_meta frontmatter "doi") (fun c ->
      let doi = PT.string_of_content ~forest:env.forest c in
      H.li
        [H.class_ "meta-item"]
        [
          H.a
            [H.class_ "doi"; H.href "https://www.doi.org/%s" doi]
            (render_content ~env c);
        ])

and render_orcid ~env frontmatter =
  optional (get_meta frontmatter "orcid") (fun c ->
      let orcid = PT.string_of_content ~forest:env.forest c in
      H.li
        [H.class_ "meta-item"]
        [
          H.a
            [H.class_ "orcid"; H.href "https://orcid.org/%s" orcid]
            (render_content ~env c);
        ])

and render_external ~env frontmatter =
  optional (get_meta frontmatter "external") (fun c ->
      let link = PT.string_of_content ~forest:env.forest c in
      H.li
        [H.class_ "meta-item"]
        [
          H.a
            [H.class_ "link external"; H.href "%s" link]
            (render_content ~env c);
        ])

and render_slides ~env frontmatter =
  optional (get_meta frontmatter "slides") (fun c ->
      let link = PT.string_of_content ~forest:env.forest c in
      H.li
        [H.class_ "meta-item"]
        [H.a [H.class_ "link external"; H.href "%s" link] [P.txt "Slides"]])

and render_video ~env frontmatter =
  optional (get_meta frontmatter "video") (fun c ->
      let link = PT.string_of_content ~forest:env.forest c in
      H.li
        [H.class_ "meta-item"]
        [H.a [H.class_ "link external"; H.href "%s" link] [P.txt "Video"]])

and render_bibtex ~env frontmatter =
  optional (get_meta frontmatter "bibtex") (fun c ->
      H.pre [] (render_content ~env c))

and render_tree_taxon_with_number ~env ~suffix
    (T.{taxon; _} : T.(content frontmatter)) =
  optional taxon (fun content ->
      H.null @@ render_content ~env content @ [suffix])

and render_title ~env (frontmatter : T.(content frontmatter)) =
  render_content ~env
    (State.get_expanded_title ?scope:env.scope frontmatter env.forest)

and render_display_uri ~env ?(slug = false) uri : P.node =
  match uri with
  | None -> H.null []
  | Some uri ->
    let path_string =
      if URI.host uri = Some "docs" then begin
        let path_string = URI.display_path_string ~base:Config.docs_url uri in
        Format.asprintf "docs/%s" path_string
      end
      else URI.display_path_string ~base:env.forest.config.url uri
    in
    H.a
      [
        (if slug then H.class_ "slug" else H.null_); H.href "%s" (route ~env uri);
      ]
      [P.txt "["; P.txt "%s" path_string; P.txt "]"]

and render_source_path ~(env : env) (frontmatter : T.(content frontmatter)) =
  (* TODO: Check dev mode *)
  match frontmatter.source_path with
  | Some source_path when env.forest.dev ->
    H.a
      [H.class_ "edit-button"; H.href "vscode://file%s" source_path]
      [P.txt "[edit]"]
  | _ -> H.null []

and render_frontmatter ~env (frontmatter : _ T.frontmatter) : P.node =
  H.header []
    [
      H.h1 []
        [
          H.span
            [H.class_ "taxon"]
            [render_tree_taxon_with_number ~env ~suffix:(P.txt " ") frontmatter];
          H.null @@ render_title ~env frontmatter;
          P.txt " ";
          render_display_uri ~env ~slug:true frontmatter.uri;
          P.txt " ";
          render_source_path ~env frontmatter;
        ];
      H.div
        [H.class_ "metadata"]
        [
          H.ul []
            [
              H.null @@ render_dates ~env frontmatter.dates;
              render_authors ~env frontmatter;
              render_position ~env frontmatter;
              render_institution ~env frontmatter;
              render_venue ~env frontmatter;
              render_source ~env frontmatter;
              render_doi ~env frontmatter;
              render_orcid ~env frontmatter;
              render_external ~env frontmatter;
              render_slides ~env frontmatter;
              render_video ~env frontmatter;
            ];
        ];
    ]

and render_section ~env ({flags; mainmatter; frontmatter} : T.content T.section)
    : P.node =
  let T.{metadata_shown; header_shown; expanded; hidden_when_empty; _} =
    flags
  in
  let id = generate_id frontmatter in
  let open_ = conditional_ (not @@ is_set_to false expanded) H.open_ in
  if hidden_when_empty = Some true && mainmatter = T.Content [] then H.null []
  else
    H.section
      [
        (if is_set_to false metadata_shown then H.class_ "block hide-metadata"
         else H.class_ "block");
      ]
      [
        (if Loop_detection.have_seen_uri_opt frontmatter.uri env.loops then
           P.txt "Transclusion loop detected, rendering stopped."
         else if not @@ is_set_to false header_shown then
           H.details
             [open_; H.id "%s" id]
             [
               H.summary [] [render_frontmatter ~env frontmatter];
               (let env =
                  {
                    env with
                    loops =
                      Loop_detection.add_seen_uri_opt frontmatter.uri env.loops;
                    scope = frontmatter.uri;
                  }
                in
                H.null @@ render_content ~env mainmatter);
               render_bibtex ~env frontmatter;
             ]
         else H.null @@ render_content ~env mainmatter);
      ]

(* NOTE: There is a little problem when rendering the backmatter. We want
         to hide empty backmatter sections. In the old XML + XSLT workflow,
         this was achieved by evaluating the backmatter query and rendering the
         XML. The XSLT template could then hide the entire section if it was
         empty. At first glance it does not seem possible to do this in one
         pass and simultaneously reusing the content renderer for the
         backmatter. For now we solve this by making some assumptions about the
         shape of the backmatter. I am fine with asserting here because failure
         means something is catastrophically wrong with my understanding of the
         code. By necessity there is some code duplication between render_backmatter and render_section.*)

let render_backmatter ~env (T.Content backmatter : T.content) : P.node =
  let env = {env with in_backmatter = true} in
  H.null
  @@ List.map
       (function
         | T.(
             Section
               {
                 mainmatter = Content [Results_of_datalog_query q];
                 frontmatter;
                 _;
               }) -> begin
           let article_to_section =
             T.article_to_section
               ~flags:
                 {
                   T.default_section_flags with
                   expanded = Some false;
                   numbered = Some false;
                   included_in_toc = Some false;
                   metadata_shown = Some true;
                 }
           in
           let results =
             Forest.run_datalog_query env.forest.graphs q
             |> Forest_util.get_sorted_articles ~forest:env.forest
             |> List.map (fun article ->
                 let section = article_to_section article in
                 render_section ~env section)
           in
           match results with
           | [] -> H.null []
           | _ ->
             H.section
               [H.class_ "block"]
               [
                 H.details [H.open_]
                   [
                     H.summary []
                       (render_frontmatter ~env frontmatter :: results);
                   ];
               ]
         end
         | _ -> assert false)
       backmatter

let render_article ~env (article : T.content T.article) : P.node =
  let should_render_backmatter = not @@ is_home ~env article.frontmatter.uri in
  H.article []
    [
      H.section
        [H.class_ "block"]
        [
          H.details [H.open_]
            (H.summary [] [render_frontmatter ~env article.frontmatter]
             :: render_content
                  ~env:
                    {
                      env with
                      loops =
                        Loop_detection.add_seen_uri_opt article.frontmatter.uri
                          env.loops;
                    }
                  article.mainmatter
            @ [render_bibtex ~env article.frontmatter]);
        ];
      conditional should_render_backmatter
      @@ H.footer [] [render_backmatter ~env article.backmatter];
    ]

let rec render_toc_item ~env node =
  let@ ({uri; title; _} as frontmatter), T.Content mainmatter =
    Option.map
    @~
    match node with
    | T.Transclude ({target = Full _ | Mainmatter; _} as transclusion) ->
      let@ T.{frontmatter; mainmatter; _} =
        Option.map @~ (State.get_section ~forest:env.forest) transclusion
      in
      (frontmatter, mainmatter)
    | T.Section {frontmatter; mainmatter; _} -> Some (frontmatter, mainmatter)
    | _ -> None
  in
  let id = generate_id frontmatter in
  H.li []
    [
      H.a
        [
          H.class_ "bullet";
          (fun uri ->
            match uri with
            | Some uri -> H.href "%s" (route ~env uri)
            | _ -> H.href "%s" id)
            uri;
          optional_ title (fun title ->
              let title = PT.string_of_content ~forest:env.forest title in
              let display_uri =
                Option.value ~default:""
                @@ Option.map
                     (fun uri ->
                       Format.sprintf "[%s]"
                       @@ URI.display_path_string ~base:env.forest.config.url
                            uri)
                     uri
              in
              H.title_ "%s%s" title display_uri);
        ]
        [P.txt "■"];
      H.span
        [H.class_ "link local"; P.string_attr "data-target" "#%s" id]
        [
          H.span
            [H.class_ "taxon"]
            [render_tree_taxon_with_number ~env ~suffix:(P.txt " ") frontmatter];
          H.null @@ render_title ~env frontmatter;
        ];
      render_toc ~env:{env with scope = uri} mainmatter;
    ]

and render_toc ~env mainmatter =
  assert (not env.in_backmatter);
  let items =
    List.filter_map (fun node -> render_toc_item ~env node) mainmatter
  in
  conditional (List.length items > 0) @@ H.ul [H.class_ "block"] items

(* Just used by the atom client *)
let render_article_as_div ~(forest : State.t) (article : T.content T.article) :
    P.node =
  let reserved = [{prefix = ""; xmlns = "http://www.w3.org/1999/xhtml"}] in
  let env = {(default_env ~forest) with scope = article.frontmatter.uri} in
  H.div
    (List.map render_xmlns_prefix reserved)
    [H.null @@ render_content ~env article.mainmatter]

let render_page ~forest ?(mode = Static)
    ({frontmatter; mainmatter = T.Content mainmatter; _} as tree : _ T.article)
    : P.node * Error.t list =
  let result = ref None in
  let errors =
    let@ () = Error.collect in
    let env = {(default_env ~forest) with scope = frontmatter.uri; mode} in
    let ttl =
      match frontmatter.title with
      | None -> (* FIXME: *) ""
      | Some _ ->
        let title =
          State.get_expanded_title ?scope:env.scope frontmatter env.forest
        in
        PT.string_of_content ~forest:env.forest title
    in
    let is_home = is_home ~env frontmatter.uri in
    let dev = forest.dev in
    let content =
      [
        render_article ~env tree;
        (conditional (should_render_toc tree)
        @@ H.(
             nav
               [id "toc"]
               [
                 div
                   [class_ "block"]
                   [
                     h1 [] [P.txt "Table of Contents"];
                     render_toc ~env mainmatter;
                   ];
               ]));
      ]
    in
    result :=
      Option.some
      @@ Templates.page ~render_header:true ~dev ~is_home ~title_string:ttl
           ~source_path:frontmatter.source_path ~mode content
  in
  Seq.iter
    (fun error ->
      let uri =
        match error with
        | Error.Broken_link {href; _} | Error.Broken_transclusion {href; _} ->
          Some href
        | _ -> None
      in
      match uri with
      | Some uri ->
        if URI.Set.mem uri forest.broken_links then ()
        else begin
          Error.print error;
          forest.broken_links <- URI.Set.add uri forest.broken_links
        end
      | None -> Error.print error)
    errors;
  (Option.get !result, List.of_seq errors)

let html_redirect ~path =
  H.html []
    [
      H.head []
        [
          H.meta [H.http_equiv `refresh; H.content "0;url=%s" path];
          H.meta [H.charset "utf-8"];
        ];
    ]
