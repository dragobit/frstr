open Forester_prelude
open Forester_core
open Forester_forest
open Forester_compiler

module M = Iri_map
module T = Xml_tree
module G = Forest_graphs.Make ()

module EP = Eio.Path

type env = Eio_unix.Stdenv.base
type dir = Eio.Fs.dir_ty EP.t

let output_dir_name = "output"

module type S = sig
  val parse_trees_in_dirs :
    dev: bool ->
    ?ignore_malformed: bool ->
    Eio.Fs.dir_ty Eio.Path.t list ->
    Code.tree list

  val plant_forest_from_dirs :
    env: env ->
    host: string option ->
    dev: bool ->
    dir list ->
    (unit, [`Conflict of string
    | `Test_was of Database.Store.tree option
    | `Too_many_retries of int]) result

  val render_forest :
    env: env ->
    dev: bool ->
    host: string option ->
    home: string option ->
    stylesheet: string ->
    unit

  val copy_contents_of_dir :
    env: env ->
    dir ->
    unit

  val create_tree :
    env: env ->
    dest: dir ->
    prefix: string ->
    template: string option ->
    mode: [`Sequential | `Random] ->
    string

  val json_manifest :
    host: string option ->
    home: string option ->
    dev: bool ->
    string

  val complete :
    host: string option ->
    string ->
    (iri * string) Seq.t
end

module Make (S: sig val db : Database.repo end) : S = struct

  let main_branch = Database.Store.main S.db

  module F = Forest.Make(S)(G)
  module FU = Forest_util.Make(F)
  module PT = Plain_text_client.Make(F)
  module C = T.Comparators(PT)

  let get_sorted_articles addrs =
    addrs
    |> Vertex_set.to_seq
    |> Seq.filter_map Vertex.iri_of_vertex
    |> Seq.filter_map F.get_article
    |> List.of_seq
    |> List.sort C.compare_article

  let get_all_articles () =
    get_sorted_articles @@ F.run_query @@ Query.isect []

  let rec random_not_in keys =
    let attempt = Random.int (36 * 36 * 36 * 36 - 1) in
    if List.fold_left (fun x y -> x || y) false (List.map (fun k -> k = attempt) keys) then
      random_not_in keys
    else
      attempt

  let split_addr addr =
    (* primitively check for address of form YYYY-MM-DD *)
    let date_regex = Str.regexp {|^[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]$|} in
    if Str.string_match date_regex addr 0 then
      (addr, None)
    else
      match String.rindex_opt addr '-' with
      | Some i ->
        let prefix = String.sub addr 0 i
        and suffix = String.sub addr (i + 1) (String.length addr - i - 1)
        in
        begin
          match BaseN.Base36.int_of_string suffix with
          | Some key -> prefix, Some key
          | None -> addr, None
        end
      | _ -> addr, None

  let next_addr ~prefix ~mode (addrs : string list) =
    let keys =
      let@ addr = List.filter_map @~ addrs in
      let prefix', key = split_addr addr in
      if prefix = prefix' then key else None
    in
    let next =
      match mode with
      | `Sequential -> 1 + List.fold_left max 0 keys
      | `Random -> random_not_in keys
    in
    prefix ^ "-" ^ BaseN.Base36.string_of_int next

  let create_tree ~env ~dest ~prefix ~template ~mode =
    let addrs =
      let@ article = List.filter_map @~ get_all_articles () in
      let@ iri = Option.bind article.frontmatter.iri in
      let (Absolute path | Relative path) = Iri.path iri in
      match List.rev path with
      | name :: _ -> Some name
      | _ -> None
    in
    let next = next_addr addrs ~prefix ~mode in
    let fname = next ^ ".tree" in
    let now = Date.now () in
    let template_content =
      match template with
      | None -> ""
      | Some name -> EP.load EP.(Eio.Stdenv.cwd env / "templates" / (name ^ ".tree"))
    in
    let body = Format.asprintf "\\date{%a}\n" Date.pp now in
    let create = `Exclusive 0o644 in
    let path = EP.(dest / fname) in
    EP.save ~create path @@ body ^ template_content;
    next

  let complete ~host prefix =
    let@ article = Seq.filter_map @~ List.to_seq @@ get_all_articles () in
    let@ iri = Option.bind article.frontmatter.iri in
    let@ iri = Option.bind @@ Option_util.guard Iri_scheme.is_stable_iri iri in
    let iri = Iri_scheme.relativise_iri ~host iri in
    let title =
      Format.asprintf
        "%a"
        PT.pp_content
        article.frontmatter.title
    in
    if String.starts_with ~prefix title then
      Some (iri, title)
    else
      None
  let is_hidden_file fname =
    String.starts_with ~prefix: "." fname

  let copy_contents_of_dir ~env dir =
    let cwd = Eio.Stdenv.cwd env in
    let@ fname = List.iter @~ EP.read_dir dir in
    if not @@ is_hidden_file fname then
      let path = EP.(dir / fname) in
      let source = EP.native_exn path in
      Eio_util.copy_to_dir ~env ~cwd ~source ~dest_dir: output_dir_name

  let parse_trees_in_dirs ~dev ?(ignore_malformed = false) dirs =
    let@ () = Reporter.profile "Parse trees" in
    let@ fp = List.filter_map @~ List.of_seq @@ Forest_scanner.scan_directories dirs in
    let@ _, basename = Option.bind (EP.split fp) in
    let addr = Filename.chop_extension basename in
    let native = EP.native_exn fp in
    let source_path = if dev then Some (Unix.realpath native) else None in
    match Parse.parse_file native with
    | Result.Ok code -> Some Code.{ source_path; addr = Some addr; code }
    | Result.Error _ -> None
    | exception exn ->
      if ignore_malformed then None else raise exn

  let plant_forest_from_dirs ~env ~host ~dev tree_dirs =
    let module Store = Database.Store in
    let module Tree = Database.Store.Tree in
    let parsed_trees = parse_trees_in_dirs ~dev tree_dirs in
    let message = "plant_forest_from_dirs" in
    let info () = Database.Store.Info.v ~author: "kentookura" ~message (Database.date ()) in
    let@ () = Reporter.profile "Expand, evaluate, and analyse forest" in
    Forest_reader.read_trees ~host ~env parsed_trees
    |> Iri_map.to_list
    |> List.fold_left
      (
        fun acc (iri, article) ->
          Tree.add acc (Database.path_of_iri iri) article
      )
      (Database.Store.Tree.empty ())
    |> Store.set_tree
      ~info: info
      main_branch
      []

  let json_manifest ~host ~home ~dev : string =
    let all_articles = FU.get_all_articles () in
    let module P = struct let host = host let home = home end in
    let module Client = Legacy_xml_client.Make(P)(F)() in
    let module R = Json_client.Make(F) in
    R.render Repr.(list Xml_tree.(article_t content_t)) all_articles

  let render_forest ~env ~dev ~host ~home ~stylesheet : unit =
    let module P = struct let host = host let home = home end in
    let module Client = Legacy_xml_client.Make(P)(F)() in
    let module R = Json_client.Make(F) in
    let@ () = Reporter.profile "Render forest" in
    let cwd = Eio.Stdenv.cwd env in
    let module R = Json_client.Make(F) in
    let all_articles = FU.get_all_articles () in
    begin
      let json_string = R.render Repr.(list T.(article_t content_t)) all_articles in
      EP.save ~create: (`Or_truncate 0o644) EP.(cwd / output_dir_name / "forest.json") json_string
    end;
    begin
      let@ article = Eio.Fiber.List.iter ~max_fibers: 20 @~ all_articles in
      Reporter.easy_run @@
        fun () ->
          let@ route = Option.iter @~ Option.map Client.route article.frontmatter.iri in
          let path = EP.(cwd / output_dir_name / route) in
          Eio_util.ensure_context_of_path ~perm: 0o755 path;
          let@ flow = EP.with_open_out ~create: (`Or_truncate 0o644) path in
          let@ writer = Eio.Buf_write.with_flow flow in
          Client.pp_xml ~stylesheet (Eio.Buf_write.make_formatter writer) article
    end
end
