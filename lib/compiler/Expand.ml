(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open State.Syntax

module Unit_map = URI.Map

open struct
  module R = Resolver
  module T = Types
  module Sc = R.Scope
end

module Builtins = struct
  module Transclude = struct
    let expanded_sym = Symbol.named ["transclude"; "expanded"]
    let show_heading_sym = Symbol.named ["transclude"; "heading"]
    let toc_sym = Symbol.named ["transclude"; "toc"]
    let numbered_sym = Symbol.named ["transclude"; "numbered"]
    let show_metadata_sym = Symbol.named ["transclude"; "metadata"]
  end
end

let rec expand_method_calls (base : Syn.t) : Code.t -> Syn.t * Code.t = function
  | {value = Hash_ident x; range} :: rest ->
    let base = [Range.{value = Syn.Call (base, x); range}] in
    expand_method_calls base rest
  | rest -> (base, rest)

type 'a Effect.t += Entered_range : Range.t -> unit Effect.t

let entered_range (range : Range.t) : unit =
  Effect.perform @@ Entered_range range

let rec expand_eff ~(forest : State.t) : Code.t -> Syn.t = function
  | [] -> []
  | node :: rest -> begin
    entered_range node.range;
    match node.value with
    | Hash_ident x ->
      {node with value = Text ("#" ^ x)} :: expand_eff ~forest rest
    | Text x -> {node with value = Text x} :: expand_eff ~forest rest
    | Verbatim x -> {node with value = Verbatim x} :: expand_eff ~forest rest
    | Namespace (path, body) ->
      let result =
        let@ () = Sc.section path in
        expand_eff ~forest body
      in
      result @ expand_eff ~forest rest
    | Open path ->
      Sc.modify_visible @@ R.Lang.union [R.Lang.all; R.Lang.renaming path []];
      expand_eff ~forest rest
    | Group (Squares, x) -> begin
      match x with
      | [{value = Group (Squares, y); range = yrange}] ->
        entered_range yrange;
        let y = expand_eff ~forest y in
        {node with value = Link {dest = y; title = None}}
        :: expand_eff ~forest rest
      | _ ->
        let x = expand_eff ~forest x in
        begin match rest with
        | {value = Group (Parens, y); range = yrange} :: rest ->
          entered_range yrange;
          let y = expand_eff ~forest y in
          (* TODO: merge the ranges *)
          (* Done? *)
          {
            value = Link {dest = y; title = Some x};
            range = Range.merge node.range yrange;
          }
          :: expand_eff ~forest rest
        | _ -> {node with value = Group (Squares, x)} :: expand_eff ~forest rest
        end
    end
    | Group (d, x) ->
      let x = expand_eff ~forest x in
      {node with value = Group (d, x)} :: expand_eff ~forest rest
    | Subtree (addr, nodes) ->
      let nodes =
        let@ () = Sc.section [] in
        expand_eff ~forest nodes
      in
      {node with value = Syn.Subtree (addr, nodes)} :: expand_eff ~forest rest
    | Math (m, x) ->
      let x = expand_eff ~forest x in
      {node with value = Math (m, x)} :: expand_eff ~forest rest
    | Ident path ->
      let out, rest = expand_method_calls (expand_ident node.range path) rest in
      out @ expand_eff ~forest rest
    | Xml_ident (prefix, uname) ->
      let qname = expand_xml_ident node.range (prefix, uname) in
      let attrs, rest = get_xml_attrs ~forest [] rest in
      let arg_opt, rest = get_arg_opt ~forest rest in
      {
        node with
        value = Xml_tag (qname, attrs, Option.value ~default:[] arg_opt);
      }
      :: expand_eff ~forest rest
    | Scope body ->
      let body =
        let@ () = Sc.section [] in
        expand_eff ~forest body
      in
      body @ expand_eff ~forest rest
    | Alloc x ->
      let symbol = Symbol.named x in
      Sc.include_singleton x
        (Term [Range.locate node.range (Syn.Sym symbol)], Some node.range);
      expand_eff ~forest rest
    | Put (k, v) ->
      let k = expand_ident node.range k in
      let v = expand_eff ~forest v in
      (* TODO: merge locations! the resulting location is narrowed to the 'put'
         node, and therefore breaks the nesting of locations. That could lead to
         trouble in the future. *)
      (* Kento: We have Range.merge now *)
      [{node with value = Put (k, v, expand_eff ~forest rest)}]
    | Default (k, v) ->
      let k = expand_ident node.range k in
      let v = expand_eff ~forest v in
      (* TODO: merge locations! the resulting rangeation is narrowed to the 'put'
         node, and therefore breaks the nesting of locations. That could lead to
         trouble in the future. *)
      (* Kento: We have Range.merge now *)
      [{node with value = Default (k, v, expand_eff ~forest rest)}]
    | Get k ->
      let k = expand_ident node.range k in
      {node with value = Get k} :: expand_eff ~forest rest
    | Dx_var name -> {node with value = Dx_var name} :: expand_eff ~forest rest
    | Dx_const_content x ->
      let x = expand_eff ~forest x in
      {node with value = Dx_const (`Content, x)} :: expand_eff ~forest rest
    | Dx_const_uri x ->
      let x = expand_eff ~forest x in
      {node with value = Dx_const (`Uri, x)} :: expand_eff ~forest rest
    | Dx_prop (rel, args) ->
      let rel = expand_eff ~forest rel in
      let args = List.map (expand_eff ~forest) args in
      {node with value = Dx_prop (rel, args)} :: expand_eff ~forest rest
    | Dx_query (var, pos, neg) ->
      let pos = List.map (expand_eff ~forest) pos in
      let neg = List.map (expand_eff ~forest) neg in
      {node with value = Dx_query (var, pos, neg)} :: expand_eff ~forest rest
    | Dx_sequent (concl, prems) ->
      let concl = expand_eff ~forest concl in
      let prems = List.map (expand_eff ~forest) prems in
      {node with value = Dx_sequent (concl, prems)} :: expand_eff ~forest rest
    | Fun (xs, body) ->
      let lam = expand_lambda ~forest node.range (xs, body) in
      lam :: expand_eff ~forest rest
    | Let (x, ys, def) ->
      let lam = expand_lambda ~forest node.range (ys, def) in
      let@ () = Sc.section [] in
      Sc.import_singleton x (Term [lam], Some node.range);
      expand_eff ~forest rest
    | Def (x, ys, def) ->
      let lam = expand_lambda ~forest node.range (ys, def) in
      Sc.include_singleton x (Term [lam], Some node.range);
      expand_eff ~forest rest
    | Decl_xmlns (prefix, xmlns) ->
      let path = ["xmlns"; prefix] in
      Sc.include_singleton path (Xmlns {prefix; xmlns}, Some node.range);
      expand_eff ~forest rest
    | Object {self; methods} ->
      let methods =
        let@ () = Sc.section [] in
        begin
          let@ self = Option.iter @~ self in
          let var = Range.{value = Syn.Var self; range = node.range} in
          (* TODO: correct the location *)
          Sc.import_singleton [self] (Term [var], Some node.range)
          (* TODO: correct the location*)
        end;
        List.map (expand_method ~forest) methods
      in
      {node with value = Object {self; methods}} :: expand_eff ~forest rest
    | Patch {obj; self; super; methods} ->
      let obj = expand_eff ~forest obj in
      let methods =
        let@ () = Sc.section [] in
        begin
          let@ self = Option.iter @~ self in
          (* TODO: Don't use builtin range*)
          let self_var = Range.(locate builtin_range) @@ Syn.Var self in
          Sc.import_singleton [self] (Term [self_var], Some node.range);
          let@ super = Option.iter @~ super in
          (* TODO: Don't use builtin range*)
          let super_var = Range.(locate builtin_range) @@ Syn.Var super in
          Sc.import_singleton [super] (Term [super_var], Some node.range)
        end;
        List.map (expand_method ~forest) methods
      in
      let patched = Syn.Patch {obj; self; super; methods} in
      {node with value = patched} :: expand_eff ~forest rest
    | Call (obj, meth) ->
      let obj = expand_eff ~forest obj in
      {node with value = Call (obj, meth)} :: expand_eff ~forest rest
    | Import (vis, dep) ->
      let dep_uri = URI.named_uri ~base:forest.config.url dep in
      begin match forest./{dep_uri} with
      | None ->
        let range = node.range in
        Error.yield_expand_error @@ Expand_error.import_not_found ~range dep_uri
      | Some tree -> begin
        match vis with
        | Public -> Sc.include_subtree [] tree
        | Private -> Sc.import_subtree [] tree
      end
      end;
      expand_eff ~forest rest
    | Comment _ | Error _ ->
      ignore @@ assert false;
      expand_eff ~forest rest
  end

and get_xml_attrs ~forest acc = function
  | {value = Group (Squares, [{value = Text key; range = range1}]); _}
    :: {value = Group (Braces, value); range = range2}
    :: rest ->
    entered_range range1;
    entered_range range2;
    let qname =
      expand_xml_ident range1 @@ Forester_xml_names.split_xml_qname key
    in
    let value = expand_eff ~forest value in
    get_xml_attrs ~forest (acc @ [(qname, value)]) rest
  | rest -> (acc, rest)

and get_arg_opt ~forest : Code.t -> _ = function
  | {value = Group (Braces, arg); range} :: rest ->
    entered_range range;
    (Some (expand_eff ~forest arg), rest)
  | rest -> (None, rest)

and expand_ident range path : Syn.t =
  match Sc.resolve path with
  | None ->
    let visible = Sc.get_visible () in
    [Range.{value = Syn.Unresolved_ident (visible, path); range}]
  | Some (Term x, _) ->
    let relocate Range.{value; _} = Range.{value; range} in
    List.map relocate x
  | Some (Xmlns {xmlns; prefix}, _) ->
    let _ = failwith "todo" in
    let _visible = Sc.get_visible () in
    let _msg =
      Format.asprintf "path %a resolved to xmlns:%s=\"%s\" instead of term"
        Sc.pp_path path xmlns prefix
    in
    (* Should this be a type error? *)
    Error.yield_expand_error Expand_error.(unresolved_xmlns ~range prefix);
    []

and expand_xml_ident range (prefix, uname) : T.xml_qname =
  match prefix with
  | None -> T.{xmlns = None; prefix = ""; uname}
  | Some prefix -> (
    match Sc.resolve ["xmlns"; prefix] with
    | Some (Xmlns {xmlns; prefix}, _) -> T.{xmlns = Some xmlns; prefix; uname}
    | _ ->
      Error.yield_expand_error Expand_error.(unresolved_xmlns ~range prefix);
      T.{xmlns = None; prefix; uname})

and expand_method ~forest (key, body) = (key, expand_eff ~forest body)

and expand_lambda ~forest range (xs, body) =
  let@ () = Sc.section [] in
  let xs =
    let@ strategy, x = List.map @~ xs in
    let var = Range.locate range @@ Syn.Var x in
    Sc.import_singleton [x] (Term [var], Some range);
    (strategy, x)
  in
  Range.{value = Syn.Fun (xs, expand_eff ~forest body); range}

let ignore_entered_range f x =
  let open Effect.Deep in
  try_with f x
    {
      effc =
        (fun (type a) (eff : a Effect.t) ->
          match eff with
          | Entered_range _ ->
            Option.some @@ fun (k : (a, _) continuation) -> continue k ()
          | _ -> None);
    }

let expand ~forest (xs : Code.t) : Syn.t =
  ignore_entered_range (expand_eff ~forest) xs

let builtin_xml_namespaces =
  List.to_seq
    [
      ("html", "http://www.w3.org/1999/xhtml");
      ("mml", "http://www.w3.org/1998/Math/MathML");
    ]
  |> Seq.map @@ fun (prefix, xmlns) ->
     (["xmlns"; prefix], (Syn.Xmlns {prefix; xmlns}, None))

let builtins =
  Seq.concat
  @@ List.to_seq
       [
         builtin_xml_namespaces;
         Tex_builtins.words;
         Tex_builtins.symbols;
         begin
           let open Builtins.Transclude in
           List.to_seq
             [
               expanded_sym;
               show_heading_sym;
               toc_sym;
               numbered_sym;
               show_metadata_sym;
             ]
           |> Seq.map @@ fun sym ->
              (Symbol.name sym, (Syn.Term [Range.builtin (Syn.Sym sym)], None))
         end;
         begin
           List.to_seq
             [
               (["p"], Syn.Prim `P);
               (["em"], Syn.Prim `Em);
               (["strong"], Syn.Prim `Strong);
               (["li"], Syn.Prim `Li);
               (["ol"], Syn.Prim `Ol);
               (["ul"], Syn.Prim `Ul);
               (["code"], Syn.Prim `Code);
               (["blockquote"], Syn.Prim `Blockquote);
               (["pre"], Syn.Prim `Pre);
               (["figure"], Syn.Prim `Figure);
               (["figcaption"], Syn.Prim `Figcaption);
               (["transclude"], Syn.Transclude);
               (["tex"], Syn.Embed_tex);
               (["ref"], Syn.Ref);
               (["title"], Syn.Title);
               (["taxon"], Syn.Taxon);
               (["date"], Syn.Date);
               (["meta"], Syn.Meta);
               (["author"], Syn.Attribution (Author, `Uri));
               (["author"; "literal"], Syn.Attribution (Author, `Content));
               (["contributor"], Syn.Attribution (Contributor, `Uri));
               ( ["contributor"; "literal"],
                 Syn.Attribution (Contributor, `Content) );
               (["parent"], Syn.Parent);
               (["number"], Syn.Number);
               (["tag"], Syn.Tag `Content);
               (["query"], Syn.Results_of_query);
               (["rel"; "has-tag"], Syn.Text Builtin_relation.has_tag);
               (["rel"; "has-taxon"], Syn.Text Builtin_relation.has_taxon);
               (["rel"; "has-author"], Syn.Text Builtin_relation.has_author);
               ( ["rel"; "has-direct-contributor"],
                 Syn.Text Builtin_relation.has_direct_contributor );
               (["rel"; "transcludes"], Syn.Text Builtin_relation.transcludes);
               ( ["rel"; "transcludes"; "transitive-closure"],
                 Syn.Text Builtin_relation.transcludes_tc );
               ( ["rel"; "transcludes"; "reflexive-transitive-closure"],
                 Syn.Text Builtin_relation.transcludes_rtc );
               (["rel"; "links-to"], Syn.Text Builtin_relation.links_to);
               (["rel"; "is-reference"], Syn.Text Builtin_relation.is_reference);
               (["rel"; "is-person"], Syn.Text Builtin_relation.is_person);
               (["rel"; "is-node"], Syn.Text Builtin_relation.is_node);
               (["rel"; "is-article"], Syn.Text Builtin_relation.is_article);
               (["rel"; "is-asset"], Syn.Text Builtin_relation.is_asset);
               (["rel"; "in-host"], Syn.Text Builtin_relation.in_host);
               (["execute"], Syn.Dx_execute);
               (["route-asset"], Syn.Route_asset);
               ( ["syndicate-query-as-json-blob"],
                 Syn.Syndicate_query_as_json_blob );
               ( ["syndicate-current-tree-as-atom-feed"],
                 Syn.Syndicate_current_tree_as_atom_feed );
               (["current-tree"], Syn.Current_tree);
             ]
           |> Seq.map @@ fun (path, node) ->
              (path, (Syn.Term [Range.builtin node], None))
         end;
       ]

let initial_visible_trie : (Syn.resolver_data, Range.t option) Trie.t =
  Yuujinchou.Trie.of_seq builtins

let expand_tree_inner ~forest (code : Tree.(parsed tree)) : Tree.(expanded tree)
    =
  let@ () = Sc.section [] in
  let nodes = expand_eff ~forest Tree.Parsed.(nodes code) in
  let units = Sc.get_export () in
  let tree : Tree.expanded = {nodes; code = Tree.Parsed.nodes code; units} in
  let source = Tree.Parsed.source code in
  Tree.Expanded.create ~source tree

let expand_tree ~(forest : State.t) (code : Tree.(parsed tree)) :
    Tree.(expanded tree) * Error.t list =
  let result = ref None in
  let errors =
    let@ () = Error.collect in
    Sc.run ~init_visible:initial_visible_trie @@ fun () ->
    let expanded_tree = ignore_entered_range (expand_tree_inner ~forest) code in
    result := Some expanded_tree
  in
  (Option.get !result, List.of_seq errors)
