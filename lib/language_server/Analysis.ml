(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_prelude
open Forester_core
open Forester_compiler
open Forester_frontend

module L = Lsp.Types
module T = Types
module EP = Eio.Path
module F = Forester_forest.Forest.Make(Forester_forest.Forest_graphs.Make ())
module FU = Forester_forest.Forest_util.Make(F)

let list_trees_in_dir ~env = fun d ->
    Eio.Path.read_dir (EP.(env#cwd / d))
    |> List.filter_map
      (
        fun p ->
          let fp = Eio.Path.(env#cwd / d / p) in
          match EP.split fp with
          | Some (_, basename) ->
            if Eio.Path.is_file fp then
              begin
                if Filename.extension basename = ".tree" then
                  let addr = Filename.chop_extension basename in
                  Some (addr, fp)
                else None
              end
            else None
          | None -> None
      )

module Code_set = Set.Make(struct
  type t = Code.tree
  (* TODO: no polymorphic compare*)
  let compare = compare
end)

let dependencies (code : Code.t) host : iri Range.located list =
  let rec analyse_deps (node : Code.node Range.located) =
    match Range.(node.value) with
    | Import (_, dep) ->
      [Range.{ loc = node.loc; value = (Iri_scheme.user_iri ~host dep) }]
    | Subtree (_, code)
    | Scope code
    | Namespace (_, code)
    | Group (_, code)
    | Math (_, code)
    | Let (_, _, code)
    | Fun (_, code)
    | Def (_, _, code) ->
      List.concat_map analyse_deps code
    | Object{ methods; _ } | Patch{ methods; _ } ->
      let@ code = List.concat_map @~ methods in
      List.concat_map analyse_deps (snd code)
    | _ ->
      []
  in
  List.concat_map
    analyse_deps
    code

let check_dependencies (server : Base.server) code =
  let rec go c acc =
    let immediate_deps = dependencies c server.config.host in
    List.fold_left
      (
        fun acc' d ->
          match Hashtbl.find_opt server.resolver Range.(d.value) with
          | None ->
            Reporter.emitf ?loc: d.loc Resource_not_found "Could not find tree %a" pp_iri d.value;
            acc'
          | Some uri ->
            begin
              match Hashtbl.find_opt server.codes uri with
              | None ->
                Reporter.emitf ?loc: d.loc Resource_not_found "Could not find tree %s" @@ Lsp.Uri.to_path uri.uri;
                acc'
              | Some tree -> go tree.code (Code_set.add tree acc')
            end
      )
      acc
      immediate_deps
  in
  go code Code_set.empty

let parse_path path = Parse.parse_string @@ EP.load path

let parse_from ~with_: cache = function
  (* Originated in memory, so no path information*)
  | `String s -> Parse.parse_string s
  | `Eio_path p -> parse_path p
  | `Uri(uri : L.TextDocumentIdentifier.t) ->
    begin
      match Hashtbl.find_opt cache uri with
      | Some doc -> Parse.parse_string (Lsp.Text_document.text doc)
      | None ->
        Error (Reporter.fatalf Internal_error "Could not find %s in the internal document store. This is a bug!" (Lsp.Uri.to_path uri.uri))
    end
  | `Iri (env, iri) ->
    begin
      match F.get_article iri with
      | Some{ frontmatter = { source_path = Some str; _ }; _ } ->
        let p = EP.(env#fs / str) in
        parse_path p
      | _ ->
        Result.error @@
          Reporter.diagnosticf
            (Tree_not_found iri)
            "could not find tree %a "
            pp_iri
            iri
    end

let check (server : Base.server) uri =
  let res = parse_from (`Uri L.TextDocumentIdentifier.{ uri = uri }) ~with_: server.documents in
  match res with
  | Ok code ->
    let tree = Code.{ source_path = None; addr = None; code } in
    let trans_deps = check_dependencies server code in
    let trees = trans_deps |> Code_set.to_list in
    let units, _expanded_trees =
      Forest_reader.expand
        ~host: server.config.host
        [tree]
    (* (tree :: trees) *)
    in

    (* let loc = Range.make LspShims.Loc.lsp_ in *)
    (* Reporter.emitf Internal_error "I am being called" *)
    ()
  | Error diagnostic ->
    Reporter.emitf Internal_error "parse error"
(* Reporter.emit_diagnostic diagnostic *)

let extract_addr (node : Code.node Range.located) : string option =
  match node.value with
  | Group (Braces, [{ value = Text addr; _ }])
  | Group (Parens, [{ value = Text addr; _ }])
  | Group (Squares, [{ value = Group (Squares, [{ value = Text addr; _ }]); _ }]) ->
    Some addr
  | Text _ | Verbatim _ | Math (_, _) | Ident _ | Hash_ident _ | Xml_ident _ | Subtree (_, _) | Let (_, _, _) | Open _ | Scope _ | Put (_, _) | Default (_, _) | Get _ | Fun (_, _) | Object _ | Patch _ | Call (_, _) | Import (_, _) | Def (_, _, _) | Decl_xmlns (_, _) | Alloc _ | Namespace (_, _) | _ -> None

let _ =
  assert (
    extract_addr @@
      Range.{
        loc = None;
        value = Group (Parens, [{ value = Text "foo"; loc = None }])
      }
    = Some "foo"
  )

let rec flatten (tree : Code.t) : Code.t =
  tree
  |> List.concat_map @@
    fun (node : 'a Range.located) ->
      match node.value with
      | Code.Subtree (_, tree) -> flatten tree
      | Code.Scope tree -> flatten tree
      | _ -> [node]

let within ~range: (a, b) x = a <= x && x <= b

let is_at = fun
      ~(position : Lsp.Types.Position.t)
      (located : _ Range.located)
    ->
    match located.loc with
    | Some loc ->
      begin
        match Range.view loc with
        | `Range (start, end_) ->
          within ~range: (start.line_num, end_.line_num) (position.line + 1)
          && within
            ~range: ((start.offset - start.start_of_line), (end_.offset - end_.start_of_line - 1))
            position.character
        | _ -> false
      end
    | None -> false

let is_in = fun ~(range : Lsp.Types.Range.t) doc (position : Range.position) ->
    (* WARNING: This is probably very wrong *)
    match position with
    | { source; offset; start_of_line; line_num } ->
      let start = LspShims.Loc.pos_of_lsp_pos doc range.start in
      let end_ = LspShims.Loc.pos_of_lsp_pos doc range.end_ in
      within
        ~range: (start.offset, end_.offset)
        offset

let node_at ~(position : Lsp.Types.Position.t) (code : _) : _ option =
  let flattened = flatten code in
  List.find_opt (is_at ~position) flattened

let addr_at ~(position : Lsp.Types.Position.t) (code : _) : _ option =
  Option.bind (node_at ~position code) extract_addr
