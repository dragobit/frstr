open Forester_prelude
open Forester_core
open Forester_forest
open Forester_compiler

module M = Iri_map
module T = Xml_tree
module G = Forest_graphs.Make ()
module I = struct
  let config = Irmin_git.config "/tmp/test-remote"
end
(* FIXME: Uncommenting this results in an error:

  Fatal error: exception Stdlib.Effect.Unhandled(Eio__core__Cancel.Get_context)
  Raised by primitive operation at Eio__core__Fiber.check in file "lib_eio/core/fiber.ml" (inlined), line 172, characters 12-45
  Called from Lwt_eio.run_lwt in file "lib/lwt_eio.ml", line 267, characters 2-16
  Called from Irmin_git__Backend.Make.Repo.v in file "src/irmin-git/backend.ml", line 105, characters 14-59
  Called from Forester_frontend__Cache.Make.handle in file "lib/frontend/Cache.ml", line 78, characters 15-36
  Called from Forester_frontend__Forester.Store in file "lib/frontend/Forester.ml", line 12, characters 15-31
*)

(* module Store = Cache.Make(I)(G)     *)

(* I would like to pass the store here *)
(*                                 |   *)
module F = Forest.Make(Forest.Hashtbl_storage) (G)
module FU = Forest_util.Make(F)
module PT = Plain_text_client.Make(F)
module C = T.Comparators(PT)
module EP = Eio.Path

type env = Eio_unix.Stdenv.base
type dir = Eio.Fs.dir_ty EP.t

let output_dir_name = "output"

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
  (* let addrs =
    let@ article = List.filter_map @~ get_all_articles () in
    match article.frontmatter.addr with
    | Addr.User_addr x -> Some x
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
  next *)
  failwith "TODO!!!"

let complete prefix =
  let@ article = Seq.filter_map @~ List.to_seq @@ get_all_articles () in
  let@ iri = Option.bind article.frontmatter.iri in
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

let plant_forest_from_dirs ~env ~host ~dev tree_dirs : unit =
  let parsed_trees = parse_trees_in_dirs ~dev tree_dirs in
  let@ () = Reporter.profile "Expand, evaluate, and analyse forest" in
  let@ _, article = Seq.iter @~ Iri_map.to_seq @@ Forest_reader.read_trees ~host ~env parsed_trees in
  F.plant_article article

let json_manifest ~host ~root ~dev : string =
  let all_articles = FU.get_all_articles () in
  let module P = struct let host = host let root = root end in
  let module Client = Legacy_xml_client.Make(P)(F)() in
  let module R = Json_client.Make(F) in
  R.print Repr.(list T.(article_t content_t)) all_articles

let render_forest ~env ~dev ~host ~root ~stylesheet : unit =
  let module P = struct let host = host let root = root end in
  let module Client = Legacy_xml_client.Make(P)(F)() in
  let module R = Json_client.Make(F) in
  let all_articles = FU.get_all_articles () in
  let perm = 0o755 in
  begin
    let json_string = R.print Repr.(list T.(article_t content_t)) all_articles in
    EP.save ~create: (`Or_truncate 0o644) EP.(cwd / output_dir_name / "forest.json") json_string
  end;
  begin
    let@ article = Eio.Fiber.List.iter ~max_fibers: 20 @~ all_articles in
    Reporter.easy_run @@
      fun () ->
        let@ route = Option.iter @~ Option.map Client.route article.frontmatter.iri in
        let path = EP.(cwd / output_dir_name / route) in
        Eio_util.ensure_context_of_path ~perm path;
        let@ flow = EP.with_open_out ~create: (`Or_truncate perm) path in
        let@ writer = Eio.Buf_write.with_flow flow in
        Client.pp_xml ~stylesheet (Eio.Buf_write.make_formatter writer) article
  end
