(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *
 *)

open Forester_prelude
open Forester_core
open Forester_compiler

module T = Types
module EP = Eio.Path
module G = Forester_forest.Forest_graphs.Make ()

exception Impossible

type uri = Lsp.Uri.t
type diagnostic = Reporter.diagnostic

let parse_path path =
  let content = EP.load path in
  let path = EP.native_exn path |> Unix.realpath in
  Parse.parse ~source: (`File path) (Lexing.from_string content)

let parse_from = function
  | `String s -> Parse.parse_string ?source: None s
  | `Eio_path p -> parse_path p
  | `Text_document d ->
    let source = Lsp.Text_document.documentUri d |> Lsp.Uri.to_string in
    Parse.parse_string ~source: (`File source) (Lsp.Text_document.text d)

type _ forest =
  | Raw : (Lsp.Uri.t, Lsp.Text_document.t) Hashtbl.t -> Lsp.Text_document.t forest
  | Parsed : string * Import_graph.t * (Lsp.Uri.t, Code.tree option * diagnostic list) Hashtbl.t -> Code.tree forest
  | Expanded :
    Expand.Env.t
    * (Lsp.Uri.t, Syn.t option * diagnostic list) Hashtbl.t ->
      Syn.t forest
  | Final : (Lsp.Uri.t, Eval.result option * diagnostic list) Hashtbl.t -> Eval.result forest

type _ resolver =
  | Code : (iri, Code.tree) Hashtbl.t -> Code.tree resolver
  | Path : (iri, Eio.Fs.dir_ty Eio.Path.t) Hashtbl.t -> Eio.Fs.dir_ty Eio.Path.t resolver

let resolver_of_tree_dirs ~host tree_dirs =
  let tbl =
    tree_dirs
    |> Forest_scanner.scan_directories
    |> Seq.map
      (
        fun path ->
          let iri =
            Eio.Path.native_exn path
            |> Util.path_to_iri ~host
          in
          (iri, path)
      )
    |> Hashtbl.of_seq
  in
  Path tbl

let resolve_tree
    : type a. a resolver -> iri -> Code.tree option
  = fun resolver iri ->
    match resolver with
    | Code tbl -> Hashtbl.find_opt tbl iri
    | Path tbl ->
      match Hashtbl.find_opt tbl iri with
      | None -> None
      | Some path ->
        match parse_from (`Eio_path path) with
        | Error _ ->
          None
        | Ok code ->
          let@ _, basename = Option.bind @@ EP.split path in
          let source_path = path |> EP.native_exn |> Unix.realpath |> Option.some in
          let addr = Some (Filename.chop_extension basename) in
          Some Code.{ code; source_path; addr }

let get
    : type a. Lsp.Uri.t -> a forest -> a option
  = fun uri forest ->
    match forest with
    | Raw f -> Hashtbl.find_opt f uri
    | Parsed (_, _, f) ->
      begin
        match Hashtbl.find_opt f uri with
        | None -> None
        | Some (parsed, _) -> parsed
      end
    | Expanded (_, f) -> Option.bind (Hashtbl.find_opt f uri) fst
    | Final f ->
      match Hashtbl.find_opt f uri with
      | None -> None
      | Some (result, _) ->
        result

let graph : Code.tree forest -> Import_graph.t = function
  | Parsed (_, g, _) -> g
  | Raw _ -> assert false

let get_results : type a. a forest -> (_, a option * diagnostic list) Hashtbl.t = fun forest ->
    match forest with
    | Raw _ -> raise Impossible
    | Parsed (_, _, f) -> f
    | Expanded (_, f) -> f
    | Final f -> f

let to_table : type a. a forest -> (_, a) Hashtbl.t = fun forest ->
    match forest with
    | Raw f -> f
    | Parsed (_, _, f) ->
      let t = Hashtbl.create (Hashtbl.length f) in
      Hashtbl.iter
        (
          fun uri (tree, _) ->
            match tree with
            | None -> ()
            | Some tree ->
              Hashtbl.add t uri tree
        )
        f;
      t
    | Expanded (_, f) ->
      let t = Hashtbl.create (Hashtbl.length f) in
      Hashtbl.iter
        (
          fun uri (tree, _) ->
            match tree with
            | None -> ()
            | Some tree ->
              Hashtbl.add t uri tree
        )
        f;
      t
    | Final f ->
      let t = Hashtbl.create (Hashtbl.length f) in
      Hashtbl.iter
        (
          fun uri (tree, _) ->
            match tree with
            | None -> ()
            | Some tree ->
              Hashtbl.add t uri tree
        )
        f;
      t

let to_legacy_forest
    : Eval.result forest ->
    (module Forester_forest.Forest.S)
  = fun forest ->
    let resources =
      forest
      |> to_table
      |> Hashtbl.to_seq
      |> Seq.concat_map
        (
          fun (_, result) ->
            Eval.(result.articles)
            |> List.filter_map
              (
                fun article ->
                  match T.(article.frontmatter.iri) with
                  | Some iri ->
                    Some (iri, T.Article article)
                  | None -> None
              )
            |> List.to_seq
        )
      |> Hashtbl.of_seq
    in
    let module P = struct let resources = Some resources end in
    let module Graphs = Forester_forest.Forest_graphs.Make () in
    (module Forester_forest.Forest.Make(Graphs)(P))

let host
    : Code.tree forest -> string
  = fun forest ->
    match forest with
    | Raw _ -> raise Impossible
    | Parsed (host, _, _) -> host

let tbl_to_resolver ~host uris =
  uris
  |> Hashtbl.to_seq_keys
  |> Seq.map
    (
      fun uri ->
        let iri = Util.uri_to_iri ~host uri in
        (iri, uri)
    )
  |> Hashtbl.of_seq

let make_resolver
    : type a b. host: string ->
    a forest ->
    (iri, Lsp.Uri.t) Hashtbl.t
  = fun ~host forest ->
    forest
    |> to_table
    |> tbl_to_resolver ~host

let analyse
    : type a. host: string ->
    ?follow: [`Shallow of iri | `Deep of iri] ->
    a resolver ->
    (Import_graph.t, Code.tree forest) Either.t
  = fun ~host ?follow resolver ->
    let gph = Import_graph.create () in
    let parsed_trees = Hashtbl.create 1000 in
    let rec analyse_tree roots addr code =
      let roots =
        Option.fold
          ~none: roots
          ~some: (
            fun x -> x :: roots
          )
          addr
      in
      analyse_code roots code;
      let@ addr = Option.iter @~ addr in
      Import_graph.add_vertex gph addr
    and analyse_node roots (node : Code.node Range.located) =
      match node.value with
      | Import (_, dep) ->
        let@ addr = List.iter @~ roots in
        Import_graph.add_edge gph dep addr;
        begin
          match follow with
          | None | Some (`Shallow _) -> ()
          | Some (`Deep _) ->
            let dep_iri = Iri_scheme.user_iri ~host dep in
            match resolve_tree resolver dep_iri with
            | None ->
              Eio.traceln "failed to resolve %a" pp_iri dep_iri;
              ()
            | Some tree ->
              begin
                match tree.source_path with
                | Some path ->
                  let uri = path |> Unix.realpath |> Lsp.Uri.of_path in
                  Hashtbl.add
                    parsed_trees
                    uri
                    (Some tree, []);
                | None -> ()
              end;
              analyse_tree [] tree.addr tree.code
        end
      | Subtree (addr, code) -> analyse_tree roots addr code
      | Scope code | Namespace (_, code) | Group (_, code) | Math (_, code) | Let (_, _, code) | Fun (_, code) | Def (_, _, code) ->
        analyse_code roots code
      | Object { methods; _ } | Patch { methods; _ } ->
        let@ _, code = List.iter @~ methods in
        analyse_code roots code
      | Dx_prop (rel, args) ->
        analyse_code roots rel;
        List.iter (analyse_code roots) args
      | Dx_sequent (concl, premises) ->
        analyse_code roots concl;
        List.iter (analyse_code roots) premises
      | Dx_query (_, positives, negatives) ->
        List.iter (analyse_code roots) positives;
        List.iter (analyse_code roots) negatives
      | _ -> ()
    and analyse_code roots code =
      List.iter (analyse_node roots) code
    in
    begin
      match follow with
      | None ->
        begin
          match resolver with
          | Code tbl ->
            Hashtbl.iter
              (
                fun _ (tree : Code.tree) ->
                  analyse_tree [] tree.addr tree.code
              )
              tbl
          | Path tbl ->
            Hashtbl.iter
              (
                fun _ path ->
                  match parse_from (`Eio_path path) with
                  | Ok code ->
                    begin
                      match EP.split path with
                      | None -> ()
                      | Some (_, basename) ->
                        let source_path = EP.native_exn path in
                        let uri = Lsp.Uri.of_path source_path in
                        let addr = Some (Filename.chop_extension basename) in
                        Hashtbl.add
                          parsed_trees
                          uri
                          (Some Code.{ code; source_path = Some source_path; addr }, []);
                        analyse_tree [] addr code
                    end
                  | Error _ ->
                    ()
              )
              tbl
        end
      | Some (`Deep iri)
      | Some (`Shallow iri) ->
        match resolve_tree resolver iri with
        | None -> ()
        | Some tree ->
          match tree.source_path with
          | None -> ()
          | Some path ->
            let uri = Unix.realpath path |> Lsp.Uri.of_path in
            Hashtbl.add
              parsed_trees
              uri
              (Some tree, []);
            analyse_tree [] tree.addr tree.code
    end;
    match follow with
    | None ->
      Left gph
    | Some _ ->
      Right (Parsed (host, gph, parsed_trees))

let units
    : Syn.tree forest -> Expand.exports Expand.Unit_map.t
  = function
  | Raw _ -> raise Impossible
  | Expanded (env, _) -> env

(*  TODO: figure out nice API to deal with diagnostics *)
let get_diagnostics
    : type a. Lsp.Uri.t -> a forest -> diagnostic list
  = fun uri forest ->
    match forest with
    | Raw _ -> []
    | Parsed (_, _, f) ->
      Option.fold
        ~some: snd
        ~none: []
        (Hashtbl.find_opt f uri)
    | Expanded (_, f) ->
      Option.fold
        ~some: snd
        ~none: []
        (Hashtbl.find_opt f uri)
    | Final f ->
      Option.fold
        ~some: snd
        ~none: []
        (Hashtbl.find_opt f uri)

let get_result
    : type a. Lsp.Uri.t -> a forest -> (a option * diagnostic list) option
  = fun uri forest ->
    match forest with
    | Raw _ -> None
    | Parsed (_, _, f) -> Hashtbl.find_opt f uri
    | Expanded (_, f) -> Hashtbl.find_opt f uri
    | Final f -> Hashtbl.find_opt f uri

let plant
    : type a. Lsp.Uri.t -> a -> a forest -> unit
  = fun uri tree forest ->
    match forest with
    | Raw f -> Hashtbl.add f uri tree
    | Parsed (_, _, f) ->
      Hashtbl.add f uri (Some tree, [])
    | Expanded (_, f) ->
      Hashtbl.add f uri (Some tree, [])
    | Final f -> Hashtbl.add f uri (Some tree, [])
    | _ -> .

let plant_diagnostics
    : type a. Lsp.Uri.t -> (a option * diagnostic list) -> a forest -> unit
  = fun uri (res, diags) forest ->
    match forest with
    | Raw _ -> ()
    | Final _ -> ()
    | Parsed (_, _, tbl) ->
      Hashtbl.add tbl uri (res, diags)
    | Expanded (_, tbl) ->
      Hashtbl.add tbl uri (res, diags)

(* let plant_articles *)
(*     : Eval.result forest -> unit *)
(*   = fun forest -> *)
(*     forest *)
(*     |> to_table *)
(*     |> Hashtbl.iter *)
(*       ( *)
(*         fun _ Eval.{ articles; _ } -> *)
(*           List.iter *)
(*             ( *)
(*               fun a -> *)
(*                 Eio.traceln "planting %a" (Format.pp_print_option pp_iri) T.(a.frontmatter.iri); *)
(*                 (*TODO:*) *)
(*                 F.plant_resource @@ T.Article a *)
(*             ) *)
(*             articles *)
(*       ) *)

let load
    : Eio.Fs.dir_ty EP.t list ->
    Lsp.Text_document.t forest
  = fun tree_dirs ->
    let forest =
      Hashtbl.create
        1000
    in
    tree_dirs
    |> Forest_scanner.scan_directories
    |> Seq.iter
      (
        fun path ->
          (* WARNING: using realpath. This is necessary because later on,
             the client will send notifications using the absolute path of
             a file.*)
          let source_path = EP.native_exn path |> Unix.realpath in
          let content = EP.load path in
          let uri = Lsp.Uri.of_path source_path in
          let tree =
            Lsp.Text_document.make
              ~position_encoding: `UTF8
              {
                textDocument =
                {
                  languageId = "forester";
                  text = content;
                  uri = uri;
                  version = 1
                }
              }
          in
          Hashtbl.add forest uri tree
      );
    Raw forest

let parse
    : host: string -> Lsp.Text_document.t forest -> Code.tree forest
  = fun ~host raw_forest ->
    let raw = to_table raw_forest in
    let parsed = Hashtbl.create (Hashtbl.length raw) in
    Hashtbl.iter
      (
        fun uri doc ->
          let text = Lsp.Text_document.text doc in
          let parse_result =
            Result.map
              (
                fun code ->
                  Code.{
                    code;
                    addr = Option.some (uri |> Util.uri_to_addr);
                    source_path = Option.some (uri |> Lsp.Uri.to_path);
                  }
              ) @@
            Result.map_error
              (fun d -> [d]) @@
            Parse.parse_string ~source: (`File (Lsp.Uri.to_path uri)) text
          in
          begin
            match parse_result with
            | Error ds -> Hashtbl.add parsed uri (None, ds)
            | Ok tree ->
              Hashtbl.add parsed uri (Some tree, [])
          end;
      )
      raw;
    let resolver =
      let tbl =
        parsed
        |> Hashtbl.to_seq
        |> Seq.filter_map
          (
            fun (uri, (tree, _)) ->
              match tree with
              | None -> None
              | Some tree -> Some (Util.uri_to_iri ~host uri, tree)
          )
        |> Hashtbl.of_seq
      in
      Code tbl
    in
    let analysis =
      analyse ~host @@
        resolver
    (* Parsed (host, Import_graph.create (), parsed) *)
    in
    match analysis with
    | Either.Left graph ->
      Parsed (host, graph, parsed)
    | Either.Right forest -> forest

let reparse
    : host: string ->
    Lsp.Text_document.t ->
    Code.tree forest ->
    Code.tree forest
  = fun ~host doc forest ->
    let import_graph_orig = graph forest in
    let uri =
      Lsp.Text_document.documentUri doc
    in
    let iri = Util.uri_to_iri ~host uri in
    let addr = Util.uri_to_addr uri in
    let dependents =
      Import_graph.dependents
        import_graph_orig
        addr
    in
    match parse_from (`Text_document doc) with
    | Ok code ->
      let resolver =
        let tbl =
          forest
          |> to_table
          |> Hashtbl.to_seq
          |> Seq.map
            (fun (uri, tree) -> (Util.uri_to_iri ~host uri, tree))
          |> Hashtbl.of_seq
        (* |> Seq.filter_map *)
        (*   ( *)
        (*     fun (uri, (tree, _)) -> *)
        (*       match tree with *)
        (*       | None -> None *)
        (*       | Some tree -> Some (Util.uri_to_iri ~host uri, tree) *)
        (*   ) *)
        (* |> Hashtbl.of_seq *)
        in
        Code tbl
      in
      let a = ref [] in
      let push e = a := e :: !a in
      let dependencies =
        analyse ~host ~follow: (`Shallow iri) resolver
        |> Either.find_left
        |> (
          function
          | None -> ()
          | Some graph ->
            Import_graph.iter_edges (fun source _ -> push source) graph
        );
        !a
      in
      let addr = Util.uri_to_addr uri in
      Import_graph.remove_vertex import_graph_orig addr;
      Import_graph.add_vertex import_graph_orig addr;
      List.iter (fun d -> Import_graph.add_edge import_graph_orig addr d) dependents;
      List.iter (fun d -> Import_graph.add_edge import_graph_orig d addr) dependencies;
      let tree = Code.{ code; addr = Some addr; source_path = Some (Lsp.Uri.to_path uri) } in
      plant uri tree forest;
      forest
    | Error d ->
      plant_diagnostics (Lsp.Text_document.documentUri doc) (None, [d]) forest;
      forest

let expand
    : ?resolver: (iri, uri) Hashtbl.t ->
    ?uri: uri ->
    host: string ->
    Code.tree forest ->
    Syn.tree forest
  = fun ?resolver ?uri ~host parsed_forest ->
    let forest = (Hashtbl.create 100) in
    let resolver =
      Option.value
        ~default: (make_resolver ~host parsed_forest)
        resolver
    in
    let import_graph =
      match uri with
      | None -> graph parsed_forest
      | Some _uri ->
        (* TODO: code below doesn't work yet. Intended purpose is to only
           construct the required portion of the import graph*)

        (* analyse ~host ~follow: (`Deep uri) parsed_forest *)
        graph parsed_forest
    in
    let task (addr : string) (units, trees) =
      let iri = Iri_scheme.user_iri ~host addr in
      match Hashtbl.find_opt resolver iri with
      | None -> units, trees
      | Some uri ->
        match get_result uri parsed_forest with
        | None -> units, trees
        | Some (tree, dgs) ->
          match tree with
          | None -> units, trees
          | Some tree ->
            let new_dgs, units, syn = Expand.expand_tree ~quit_on_failure: false units tree in
            units, (dgs @ new_dgs, uri, syn) :: trees
    in
    let env, expanded_trees =
      Import_graph.topo_fold
        task
        import_graph
        (Expand.Env.empty, [])
    in
    List.iter
      (
        fun (diagnostics, uri, syn) ->
          Hashtbl.add forest uri (Some syn, diagnostics)
      )
      expanded_trees;
    Expanded (env, forest)

let eval_all
    : host: string -> Syn.tree forest -> Eval.result forest
  = fun ~host forest ->
    let f = to_table forest in
    let tbl = Hashtbl.create 1000 in
    Hashtbl.iter
      (
        fun uri syn ->
          let source_path = Option.Some (Lsp.Uri.to_path uri) in
          let iri = Util.path_to_iri ~host (Lsp.Uri.to_path uri) in
          let diangostics, result = Eval.eval_tree ~quit_on_failure: false ~host ~source_path ~iri syn in
          Hashtbl.add tbl uri (Some result, diangostics)
      )
      f;
    Final tbl

let eval
    : host: string -> uri -> Syn.tree forest -> diagnostic list * Eval.result option
  = fun ~host uri forest ->
    match get uri forest with
    | None -> [], None
    | Some syn ->
      let source_path = Option.Some (Lsp.Uri.to_path uri) in
      let iri = Util.path_to_iri ~host (Lsp.Uri.to_path uri) in
      let a, b = Eval.eval_tree ~quit_on_failure: false ~host ~source_path ~iri syn in
      a, Some b
