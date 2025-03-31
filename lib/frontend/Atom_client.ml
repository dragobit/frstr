(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_prelude
open Forester_core
open Forester_compiler

open struct
  module T = Types
  module P = Pure_html
end

module Atom = struct
  let feed attrs =
    P.std_tag "feed" @@
      P.string_attr "xmlns" "http://www.w3.org/2005/Atom" :: attrs

  let title fmt = P.text_tag "title" fmt
  let link = P.void_tag "link"

  let href fmt = P.string_attr "href" fmt

  let updated fmt = P.text_tag "updated" fmt
  let published fmt = P.text_tag "published" fmt
  let author = P.std_tag "author"
  let contributor = P.std_tag "contributor"
  let name fmt = P.text_tag "name" fmt
  let uri fmt = P.uri_attr "uri" fmt
  let email fmt = P.uri_attr "email" fmt
  let id fmt = P.text_tag "id" fmt
  let entry = P.std_tag "entry"
  let summary = P.std_tag "summary"
  let content = P.std_tag "content"
  let type_ fmt = P.string_attr "type" fmt
  let rel fmt = P.string_attr "rel" fmt
end

open struct module A = Atom end

let get_date_range (article : _ T.article) : (Human_datetime.t * Human_datetime.t) option =
  let dates = List.sort Human_datetime.compare article.frontmatter.dates in
  try
    Some (List.hd dates, List.hd (List.rev dates))
  with
    | _ -> None

let render_title forest title_opt =
  A.title
    []
    "%s"
    begin
      match title_opt with
      | None -> "Untitled"
      | Some title -> Plain_text_client.string_of_content ~forest ~router: Fun.id title
    end

let render_dates_exn dates =
  let sorted_dates = List.sort Human_datetime.compare dates in
  let oldest, newest = List.hd sorted_dates, List.hd (List.rev sorted_dates) in
  P.HTML.null
    [
      A.published [] "%s" @@ Format.asprintf "%a" Human_datetime.pp oldest;
      A.updated [] "%s" @@ Format.asprintf "%a" Human_datetime.pp newest
    ]

let render_dates dates =
  try render_dates_exn dates with _ -> P.HTML.null []

let render_entry (forest : State.t) (article : T.content T.article) : P.node =
  A.entry
    []
    [
      (* TODO: handle authors *)
      render_title forest article.frontmatter.title;
      render_dates article.frontmatter.dates;
      begin
        match article.frontmatter.uri with
        | None -> P.HTML.null []
        | Some uri ->
          let uri_string = URI.to_string uri in
          P.HTML.null
            [
              A.link
                [
                  A.rel "alternate";
                  A.type_ "text/html";
                  A.href "%s" uri_string
                ];
              A.id [] "%s" uri_string
            ]
      end;
      A.content
        [
          A.type_ "xhtml"
        ]
        [
          Html_client.render_article ~heading_level:1 forest article
        ]
    ]

let get_sorted_articles (forest : State.t) addrs =
  let module C = Types.Comparators(struct
    let string_of_content =
      Plain_text_client.string_of_content
        ~forest
        ~router: Fun.id
  end) in
  addrs
  |> Vertex_set.to_seq
  |> Seq.filter_map Vertex.uri_of_vertex
  |> Seq.filter_map (fun uri -> State.get_article uri forest)
  |> List.of_seq
  |> List.sort C.compare_article

let get_embedded_articles (forest : State.t) (article : _ T.article) =
  let visit_node = function
    | T.Transclude {href; target = Full _; _} ->
      Vertex_set.add @@ Uri_vertex href
    | T.Section section ->
      Option.fold ~none: Fun.id ~some: (fun x -> Vertex_set.add @@ T.Uri_vertex x) section.frontmatter.uri
    | T.Results_of_datalog_query query ->
      Vertex_set.union @@ Forest.run_datalog_query forest.graphs query
    | _ -> Fun.id
  in
  let vertices = List.fold_left (Fun.flip visit_node) Vertex_set.empty @@ T.extract_content article.mainmatter in
  get_sorted_articles forest vertices

let render_feed (forest : State.t) ~(source_uri : URI.t) ~(feed_uri : URI.t) : P.node =
  (* TODO: Handle authors *)
  match State.get_article source_uri forest with
  | None -> Reporter.fatal @@ Resource_not_found source_uri
  | Some blog ->
    let articles = get_embedded_articles forest blog in
    let all_dates =
      let@ article = List.concat_map @~ blog :: articles in
      article.frontmatter.dates
    in
    let blog_uri_string = URI.to_string source_uri in
    A.feed
      []
      [
        render_dates all_dates;
        render_title forest blog.frontmatter.title;
        A.id [] "%s" blog_uri_string;
        A.link [A.rel "alternate"; A.href "%s" blog_uri_string];
        A.link [A.rel "self"; A.href "%s" @@ URI.to_string feed_uri];
        P.HTML.null @@
          let@ article = List.map @~ articles in
          render_entry forest article
      ]
