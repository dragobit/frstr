(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

open Forester_core
open Message
open Result.Syntax

open struct
  module T = Types
  module String_map = Value.String_map
  module Symbol_map = Value.Symbol_map
  module Symbol_table = Value.Symbol_table

  type located = Value.t Range.located
end

let empty_label ~range = Diagnostic.Label.createf ~priority:Primary ~range ""

let type_error ~expected ~got ~range =
  let got =
    match got with
    | Some got -> Format.asprintf "this value is of type %a" Value.pp got
    | None -> ""
  in
  match range with
  | None -> error @@ Diagnostic.createf Error ~code:Type_error ""
  | Some range ->
    error
    @@ Diagnostic.(
         createf Error ~code:Type_error
           ~labels:
             [
               Label.createf ~range ~priority:Primary
                 "this value is of type %s, but expected something of type %a"
                 got
                 (Format.pp_print_list pp_expected_value)
                 expected;
             ]
           "mismatched type")

let type_errorf ~range =
  error
  @@ Diagnostic.(createf Error ~code:Type_error ~labels:[empty_label ~range])

let extract_content ({value; range} : located) =
  match value with
  | Value.Content content -> ok content
  | v ->
    let expected = [Content] in
    let got = Some v in
    let _ = range in
    type_error ~expected ~got ~range

let extract_text_loc ({range; _} as node : located) : string Range.located res =
  let* content = extract_content node in
  let rec loop acc = function
    | [] -> Option.some @@ String.concat "" @@ Bwd.prepend acc []
    | (T.Text txt | T.CDATA txt) :: content -> loop (Bwd.snoc acc txt) content
    | T.Uri uri :: content -> loop (Bwd.snoc acc (URI.to_string uri)) content
    | _ -> None
  in
  match loop Emp (T.extract_content content) with
  | Some txt -> ok Range.{value = String.trim txt; range = node.range}
  | None ->
    let expected = [Text] in
    let got = None in
    let _ = range in
    type_error ~expected ~got ~range

let extract_text (node : located) : string res =
  let* {value; _} = extract_text_loc node in
  ok value

let extract_obj_ptr ({value; range} : located) =
  match value with
  | Obj sym -> ok sym
  | other ->
    let expected = [Obj] in
    let got = Some other in
    type_error ~expected ~got ~range

let extract_sym ({value; range} : located) =
  match value with
  | Sym sym -> ok sym
  | other ->
    let expected = [Sym] in
    let got = Some other in
    type_error ~expected ~got ~range

let extract_bool ({value; range} : located) =
  match value with
  | Content (T.Content [Text "true"]) -> ok true
  | Content (T.Content [Text "false"]) -> ok false
  | other ->
    let expected = [Bool] in
    let got = Some other in
    type_error ~expected ~got ~range

let default_backmatter ~(uri : URI.t) : T.content =
  let vtx = T.Uri_vertex uri in
  let make_section title query =
    let section =
      let frontmatter =
        T.default_frontmatter ~title:(T.Content [T.Text title]) ()
      in
      let mainmatter = T.Content [T.Results_of_datalog_query query] in
      let flags =
        {T.default_section_flags with hidden_when_empty = Some true}
      in
      T.{frontmatter; mainmatter; flags}
    in
    T.Section section
  in
  T.Content
    [
      make_section "References" @@ Builtin_queries.references_datalog vtx;
      make_section "Context" @@ Builtin_queries.context_datalog vtx;
      make_section "Backlinks" @@ Builtin_queries.backlinks_datalog vtx;
      make_section "Related" @@ Builtin_queries.related_datalog vtx;
      make_section "Contributions" @@ Builtin_queries.contributions_datalog vtx;
    ]

type eval_result = {
  articles: T.content T.article list;
  jobs: Job.job Range.located list;
}
[@@deriving show]

type eval_env = {
  mode: eval_mode;
  config: Config.t;
  lex_env: Value.t String_map.t;
  dyn_env: Value.t Symbol_map.t;
  jobs: Job.job Range.located Stack.t;
  emitted_trees: T.content T.article Stack.t;
  heap: Value.obj Symbol_table.t;
  frontmatter: T.content T.frontmatter ref;
  tape: Syn.t ref;
}

let pop_node_opt ~env =
  match env.tape.contents with
  | node :: nodes ->
    env.tape := nodes;
    Some node
  | [] -> None

let pop_arg_opt ~env =
  match env.tape.contents with
  | (Range.{value = Syn.Group (Braces, arg); _} as node) :: nodes ->
    env.tape := nodes;
    Some {node with value = arg}
  | (Range.
       {
         value =
           ( Syn.Sym _ | Syn.Verbatim _ | Syn.Var _ | Syn.Dx_sequent _
           | Syn.Dx_query _ );
         _;
       } as node)
    :: nodes ->
    env.tape := nodes;
    Some {node with value = [node]}
  | _ -> None

let pop_arg ~env ~range =
  match pop_arg_opt ~env with
  | Some arg -> ok arg
  | None ->
    let got = None in
    let expected = [Argument] in
    type_error ~got ~expected ~range

let initial_eval_env config frontmatter : eval_env =
  {
    mode = Text_mode;
    config;
    lex_env = String_map.empty;
    dyn_env = Symbol_map.empty;
    jobs = Stack.create ();
    emitted_trees = Stack.create ();
    heap = Symbol_table.create 100;
    frontmatter;
    tape = ref [];
  }

let get_current_uri ~env ~range =
  match env.frontmatter.contents.uri with
  | Some uri -> ok uri
  | None ->
    error
    @@ Diagnostic.createf Error ~code:Internal_error
         ~labels:
           (Option.fold
              ~some:(fun range -> [empty_label ~range])
              ~none:[] range)
         "No uri for tree"

let get_transclusion_flags ~env ~range =
  let get_bool key =
    let@ value = Option.bind @@ Symbol_map.find_opt key env.dyn_env in
    Result.to_option @@ extract_bool @@ Range.locate_opt range value
  in
  let module S = Expand.Builtins.Transclude in
  let open Option_util in
  let flags = T.default_section_flags in
  {
    flags with
    expanded = override (get_bool S.expanded_sym) flags.expanded;
    header_shown = override (get_bool S.show_heading_sym) flags.header_shown;
    included_in_toc = override (get_bool S.toc_sym) flags.included_in_toc;
    numbered = override (get_bool S.numbered_sym) flags.numbered;
    metadata_shown =
      override (get_bool S.show_metadata_sym) flags.metadata_shown;
  }

let resolve_uri ~env ~range str =
  match URI.of_string_exn str with
  | uri -> (
    (* If the URI is just a single component without anything else, we should
       treat it as a link to a local tree. *)
    match (URI.scheme uri, URI.host uri, URI.path_components uri) with
    | None, None, ([] | [_]) -> ok @@ URI.named_uri ~base:env.config.url str
    | _ -> ok uri
    | exception _ ->
      error
      @@ Diagnostic.createf Error ~code:Invalid_URI
           ~labels:
             (Option.fold range
                ~some:(fun range -> [empty_label ~range])
                ~none:[])
           "Invalid URI: %s" str)

let extract_uri ~env ({range; _} as node : located) =
  let* text = extract_text node in
  resolve_uri ~env ~range text

let extract_dx_term ({value; range} : located) =
  match value with
  | Dx_var name -> ok @@ Datalog_expr.Var name
  | Dx_const vtx -> ok @@ Datalog_expr.Const vtx
  | other ->
    let expected = [Datalog_term] in
    let got = Some other in
    type_error ~got ~expected ~range

let extract_dx_prop ({value; range} : located) =
  match value with
  | Dx_prop prop -> ok prop
  | other ->
    let expected = [Dx_prop] in
    let got = Some other in
    type_error ~got ~expected ~range

let extract_dx_sequent ({value; range} : located) =
  match value with
  | Dx_sequent sequent -> ok sequent
  | other ->
    let expected = [Dx_sequent] in
    let got = Some other in
    type_error ~got ~expected ~range

let extract_vertex ~env ~type_ (node : located) =
  match type_ with
  | `Content ->
    let* node = extract_content node in
    ok (T.Content_vertex node)
  | `Uri ->
    let@ uri = Result.map @~ extract_uri ~env node in
    T.Uri_vertex uri

let pp_tex_cs fmt = function
  | TeX_cs.Symbol x -> Format.fprintf fmt "\\%c" x
  | TeX_cs.Word x -> Format.fprintf fmt "\\%s " x

let rec process_tape ~env =
  match pop_node_opt ~env with
  | None -> ok @@ Value.Content (T.Content [])
  | Some node -> eval_node ~env node

and eval_tape ~env tape = process_tape ~env:{env with tape = ref tape}

and eval_pop_arg ~env ~range =
  let* {value = syn; range} = pop_arg ~env ~range in
  let* value = eval_tape ~env syn in
  ok Range.{value; range}

and pop_content_arg ~env ~range =
  eval_pop_arg ~env ~range |> Result.bind @~ extract_content

and pop_text_arg ~env ~range =
  eval_pop_arg ~env ~range |> Result.bind @~ extract_text

and pop_text_arg_loc ~env ~range =
  let* arg = eval_pop_arg ~env ~range in
  extract_text_loc arg

and eval_node ~env ({value; range} as node) : Value.t res =
  match value with
  | Var x -> eval_var ~env ~range x
  | Text str -> emit_content_node ~env ~range @@ T.Text str
  | Prim p ->
    let* content =
      pop_content_arg ~env ~range
      |> Result.map T.extract_content
      |> Result.map T.trim_whitespace
    in
    emit_content_node ~env ~range @@ T.prim p @@ T.Content content
  | Fun (xs, body) ->
    focus_clo ~env ?range env.lex_env
      (List.map (fun (info, x) -> (info, Some x)) xs)
      body
  | Ref -> begin
    match eval_pop_arg ~env ~range |> Result.bind @~ extract_uri ~env with
    | Ok href ->
      let content =
        T.Content
          [
            T.Transclude {href; target = T.Taxon};
            T.Text " ";
            T.Contextual_number href;
          ]
      in
      emit_content_node ~env ~range @@ Link {href; content}
    | Error _ ->
      let got = None in
      let expected = [URI] in
      error
      @@ Diagnostic.createf Error ~code:Type_error "Expected valid URI in ref"
  end
  | Link {title; dest} ->
    let* value = eval_tape ~env dest in
    let dest = {node with value} in
    let* href =
      match extract_uri ~env dest with
      | Ok uri -> ok uri
      | Error e ->
        let expected = [URI] in
        let got = None in
        error @@ Diagnostic.createf Error ~code:Type_error ""
    in
    let* content =
      match title with
      | None ->
        ok
        @@ T.Content
             [
               T.Transclude
                 {href; target = T.Title {empty_when_untitled = false}};
             ]
      | Some title ->
        let* value = eval_tape ~env title in
        {node with value} |> extract_content
    in
    emit_content_node ~env ~range @@ Link {href; content}
  | Math (mode, body) ->
    let* content =
      let* value = eval_tape ~env:{env with mode = TeX_mode} body in
      {node with value} |> extract_content
    in
    emit_content_node ~env ~range @@ KaTeX (mode, content)
  | Xml_tag (name, attrs, body) ->
    let rec process : _ list -> T.(content xml_attr) list = function
      | [] -> []
      | (key, v) :: attrs ->
        {
          T.key;
          value =
            (Result.get_ok
            (* TODO: handle error *)
            @@
            let* value = eval_tape ~env v in
            extract_content {node with value});
        }
        :: process attrs
    in
    let name =
      T.{prefix = name.prefix; uname = name.uname; xmlns = name.xmlns}
    in
    let* content =
      {node with value = Result.get_ok @@ eval_tape ~env body}
      |> extract_content
    in
    emit_content_node ~env ~range
    @@ T.Xml_elt {name; attrs = process attrs; content}
  | TeX_cs cs ->
    emit_content_node ~env ~range @@ T.Text (Format.asprintf "%a" pp_tex_cs cs)
  | Unresolved_ident (visible, path) ->
    let tex_cs_opt =
      match path with [name] -> TeX_cs.parse name | _ -> None
    in
    begin match (env.mode, tex_cs_opt) with
    | TeX_mode, Some (cs, rest) ->
      emit_content_node ~env ~range
      @@ T.Text (Format.asprintf "%a%s" pp_tex_cs cs rest)
    | _, _ ->
      let notes = Suggestions.create_suggestions ~visible path in
      let _ = failwith "todo: pass loc" in
      let _ = failwith "todo: use visible, path" in
      let _ =
        error @@ Diagnostic.createf Error ~notes ~code:Unresolved_identifier ""
      in
      let _ = failwith "todo: use yield" in
      emit_content_node ~env ~range
      @@ T.Text (Format.asprintf "\\%a" Resolver.Scope.pp_path path)
    end
  | Transclude ->
    let flags = get_transclusion_flags ~env ~range in
    let* href_arg = eval_pop_arg ~env ~range in
    let* href =
      Result.map_error (fun err ->
          let got = None in
          let expected = [URI] in
          Diagnostic.createf Error ~code:Type_error
            "Expected valid URI in transclusion")
      @@ extract_uri ~env href_arg
    in
    emit_content_node ~env ~range @@ T.Transclude {href; target = Full flags}
  | Subtree (addr_opt, nodes) ->
    let flags = get_transclusion_flags ~env ~range in
    let uri =
      match addr_opt with
      | Some addr -> Some (URI.named_uri ~base:env.config.url addr)
      | None -> None
    in
    let* subtree = eval_tree_inner ~env ?uri nodes in
    let frontmatter = env.frontmatter in
    let subtree =
      {
        subtree with
        frontmatter =
          {subtree.frontmatter with uri; designated_parent = !frontmatter.uri};
      }
    in
    begin match uri with
    | Some uri ->
      Stack.push subtree env.emitted_trees;
      let transclusion = T.{href = uri; target = Full flags} in
      emit_content_node ~env ~range @@ Transclude transclusion
    | None ->
      emit_content_node ~env ~range
      @@ T.Section (T.article_to_section ~flags subtree)
    end
  | Results_of_query ->
    let* arg = eval_pop_arg ~env ~range in
    begin match arg.value with
    | Value.Dx_query query ->
      emit_content_node ~env ~range @@ Results_of_datalog_query query
    | other ->
      let expected = [Dx_query] in
      let got = Some other in
      let loc = arg.range in
      error @@ Diagnostic.createf Error ~code:Type_error ""
    end
  | Syndicate_query_as_json_blob ->
    let* name = pop_text_arg ~env ~range in
    let blob_uri = URI.named_uri ~base:env.config.url @@ name ^ ".json" in
    let* query_arg = eval_pop_arg ~env ~range in
    begin match query_arg.value with
    | Dx_query query ->
      let job = Job.Syndicate (Json_blob {blob_uri; query}) in
      Stack.push (Range.locate_opt range job) env.jobs;
      process_tape ~env
    | other ->
      let expected = [Dx_query] in
      let got = Some other in
      let loc = query_arg.range in
      error @@ Diagnostic.createf Error ~code:Type_error ""
    end
  | Syndicate_current_tree_as_atom_feed ->
    let* source_uri = get_current_uri ~env ~range:node.range in
    let feed_uri = URI.append_path_component source_uri "atom.xml" in
    let job = Job.Syndicate (Atom_feed {source_uri; feed_uri}) in
    Stack.push (Range.locate_opt range job) env.jobs;
    process_tape ~env
  | Embed_tex ->
    let* preamble, body =
      let env = {env with mode = TeX_mode} in
      let* preamble =
        pop_content_arg ~env ~range |> Result.map TeX_like.string_of_content
      in
      let* body =
        pop_content_arg ~env ~range |> Result.map TeX_like.string_of_content
      in
      ok (preamble, body)
    in
    let source = LaTeX_template.to_string ~preamble ~body in
    let hash = Digest.to_hex @@ Digest.string source in
    let job = Job.{hash; source} in
    let uri = Job.uri_for_latex_to_svg_job ~base:env.config.url job in
    let content =
      T.Content
        [
          T.Xml_elt
            {
              content = T.Content [];
              name =
                {
                  uname = "img";
                  prefix = "html";
                  xmlns = Some "http://www.w3.org/1999/xhtml";
                };
              attrs =
                [
                  {
                    key = {uname = "src"; prefix = ""; xmlns = None};
                    value = T.Content [T.Route_of_uri uri];
                  };
                ];
            };
        ]
    in
    let sources =
      [
        T.{type_ = "latex"; part = "preamble"; source = preamble};
        T.{type_ = "latex"; part = "body"; source = body};
      ]
    in
    let artefact = T.{hash; content; sources} in
    Stack.push (Range.locate_opt range (Job.LaTeX_to_svg job)) env.jobs;
    emit_content_node ~env ~range @@ T.Artefact artefact
  | Route_asset ->
    let* Range.{value = source_path; range = path_range} =
      pop_text_arg_loc ~env ~range
    in
    let* uri = Asset_router.uri_of_asset ?range:path_range ~source_path () in
    emit_content_nodes ~env ~range @@ [T.Route_of_uri uri]
  | Object {self; methods} ->
    let table =
      let add (name, body) =
        Value.Method_table.add name
          Value.{body; self; super = None; env = env.lex_env}
      in
      List.fold_right add methods Value.Method_table.empty
    in
    let sym = Symbol.named ["obj"] in
    Symbol_table.replace env.heap sym Value.{prototype = None; methods = table};
    focus ~env ?range:node.range @@ Value.Obj sym
  | Patch {obj; self; super; methods} ->
    let* obj_ptr =
      let* value = eval_tape ~env obj in
      extract_obj_ptr {node with value}
    in
    let table =
      let add (name, body) =
        Value.Method_table.add name Value.{body; self; super; env = env.lex_env}
      in
      List.fold_right add methods Value.Method_table.empty
    in
    let sym = Symbol.named ["obj"] in
    Symbol_table.replace env.heap sym
      Value.{prototype = Some obj_ptr; methods = table};
    focus ~env ?range:node.range @@ Value.Obj sym
  | Group (d, body) ->
    let l, r = delim_to_strings d in
    let* content =
      let* value = eval_tape ~env body in
      let* body = extract_content {node with value} in
      ok @@ T.Content ((T.Text l :: T.extract_content body) @ [T.Text r])
    in
    focus ~env ?range:node.range @@ Value.Content (T.compress_content content)
  | Call (obj, method_name) ->
    let* sym =
      let* value = eval_tape ~env obj in
      extract_obj_ptr {node with value}
    in
    let rec call_method ~env (obj : Value.obj) =
      let proto_val = obj.prototype |> Option.map @@ fun ptr -> Value.Obj ptr in
      match Value.Method_table.find_opt method_name obj.methods with
      | Some mthd ->
        let lex_env =
          let env =
            match mthd.self with
            | None -> mthd.env
            | Some self -> String_map.add self (Value.Obj sym) mthd.env
          in
          match proto_val with
          | None -> env
          | Some proto_val -> (
            match mthd.super with
            | None -> env
            | Some super -> String_map.add super proto_val env)
        in
        eval_tape ~env:{env with lex_env} mthd.body
      | None -> (
        match obj.prototype with
        | Some proto -> call_method ~env @@ Symbol_table.find env.heap proto
        | None ->
          let _ = (method_name, obj) in
          let loc = node.range in
          error @@ Diagnostic.createf Error ~code:Unbound_method "")
    in
    let* result = call_method ~env @@ Symbol_table.find env.heap sym in
    focus ~env ?range:node.range result
  | Put (k, v, body) ->
    let* value = eval_tape ~env k in
    let* k = extract_sym {node with value} in
    let* symbol = eval_tape ~env v in
    let* body =
      eval_tape
        ~env:{env with dyn_env = Symbol_map.add k symbol env.dyn_env}
        body
    in
    focus ~env ?range:node.range body
  | Default (k, v, body) ->
    let* k =
      let* value = (eval_tape ~env) k in
      extract_sym {node with value}
    in
    let* body =
      let upd flenv =
        if Symbol_map.mem k flenv then ok flenv
        else
          let* v = eval_tape ~env v in
          ok @@ Symbol_map.add k v flenv
      in
      let* dyn_env = upd env.dyn_env in
      eval_tape ~env:{env with dyn_env} body
    in
    focus ~env ?range:node.range body
  | Get k ->
    let* k =
      let* value = eval_tape ~env k in
      extract_sym {node with value}
    in
    begin match Symbol_map.find_opt k env.dyn_env with
    | None ->
      let _ = failwith "use k" in
      let loc = node.range in
      error @@ Diagnostic.createf Error ~code:Unbound_fluid_symbol ""
    | Some v -> focus ~env ?range:node.range v
    end
  | Verbatim str -> emit_content_node ~env ~range @@ CDATA str
  | Title ->
    let* title = pop_content_arg ~env ~range in
    env.frontmatter := {env.frontmatter.contents with title = Some title};
    process_tape ~env
  | Parent ->
    let* parent_arg = eval_pop_arg ~env ~range in
    let* parent =
      Result.map_error (fun _ ->
          Diagnostic.createf Error ~code:Invalid_URI
            "Expected valid URI in parent declaration")
      @@ extract_uri ~env parent_arg
    in
    env.frontmatter :=
      {env.frontmatter.contents with designated_parent = Some parent};
    process_tape ~env
  | Meta ->
    let* k = pop_text_arg ~env ~range in
    let* v = pop_content_arg ~env ~range in
    env.frontmatter :=
      {
        env.frontmatter.contents with
        metas = env.frontmatter.contents.metas @ [(k, v)];
      };
    process_tape ~env
  | Attribution (role, type_) ->
    let* arg = eval_pop_arg ~env ~range in
    let* vertex =
      let _ = failwith "todo" in
      let* content = ok @@ T.Content_vertex (extract_content arg) in
      let@ error = Result.map_error @~ extract_vertex ~env ~type_ arg in
      let corrected_attribution_code =
        match role with
        | Author -> "\\author/literal"
        | Contributor -> "\\contributor/literal"
      in
      Diagnostic.createf Error ~code:Type_warning
        "Expected valid URI in attribution. Use `%s` instead if you intend an \
         unlinked attribution."
        corrected_attribution_code
    in
    let attribution = T.{role; vertex} in
    env.frontmatter :=
      {
        env.frontmatter.contents with
        attributions = env.frontmatter.contents.attributions @ [attribution];
      };
    process_tape ~env
  | Tag type_ ->
    let* arg = eval_pop_arg ~env ~range in
    let* vertex =
      let _ = failwith "todo" in
      let* content = ok @@ T.Content_vertex (extract_content arg) in
      let@ error = Result.map_error @~ extract_vertex ~env ~type_ arg in
      let corrected = "\\tag/content" in
      let _ = range in
      Diagnostic.createf Error ~code:Type_warning
        "Expected valid URI in tag. Use `%s` instead if you intend an unlinked \
         attribution."
        corrected
    in
    env.frontmatter :=
      {
        env.frontmatter.contents with
        tags = env.frontmatter.contents.tags @ [vertex];
      };
    process_tape ~env
  | Date ->
    let* date_str = pop_text_arg ~env ~range in
    begin match Human_datetime.parse_string date_str with
    | None ->
      let loc = node.range in
      error @@ Diagnostic.createf Error ~code:Parse_error ""
      (*"Invalid date string `%s`" date_str*)
    | Some date ->
      env.frontmatter :=
        {
          env.frontmatter.contents with
          dates = env.frontmatter.contents.dates @ [date];
        };
      process_tape ~env
    end
  | Number ->
    let* num = pop_text_arg ~env ~range in
    env.frontmatter := {env.frontmatter.contents with number = Some num};
    process_tape ~env
  | Taxon ->
    let* taxon = pop_content_arg ~env ~range in
    env.frontmatter := {env.frontmatter.contents with taxon = Some taxon};
    process_tape ~env
  | Sym sym -> focus ~env ?range:node.range @@ Value.Sym sym
  | Dx_prop (rel, args) ->
    let* value = eval_tape ~env rel in
    let* rel = extract_text {node with value} in
    let errors, args =
      let@ arg = List_util.error_partition @~ args in
      let* value = eval_tape ~env arg in
      extract_dx_term {node with value}
    in
    focus ~env ?range:node.range @@ Dx_prop {rel; args}
  | Dx_sequent (conclusion, premises) ->
    let* conclusion =
      let* value = eval_tape ~env conclusion in
      extract_dx_prop {node with value}
    in
    let errors, premises =
      let@ premise = List_util.error_partition @~ premises in
      let* value = eval_tape ~env premise in
      extract_dx_prop {node with value}
    in
    focus ~env ?range:node.range @@ Dx_sequent {conclusion; premises}
  | Dx_query (var, positives, negatives) ->
    let errors, positives =
      let@ premise = List_util.error_partition @~ positives in
      let* value = eval_tape ~env premise in
      extract_dx_prop {node with value}
    in
    let errors, negatives =
      let@ premise = List_util.error_partition @~ negatives in
      let* value = eval_tape ~env premise in
      extract_dx_prop {node with value}
    in
    focus ~env ?range:node.range @@ Dx_query {var; positives; negatives}
  | Dx_var name -> focus ~env ?range:node.range @@ Dx_var name
  | Dx_const (type_, arg) ->
    let* value = eval_tape ~env arg in
    let arg = {node with value} in
    let* const =
      match type_ with
      | `Content ->
        let* vtx = extract_content arg in
        ok @@ T.Content_vertex vtx
      | `Uri -> begin
        match extract_uri ~env arg with
        | Ok uri -> ok @@ T.Uri_vertex uri
        | Error _ ->
          let loc = range in
          error
          @@ Diagnostic.createf Error ~code:Invalid_URI
               "Expected valid URI in datalog constant expression."
      end
    in
    focus ~env ?range:node.range @@ Dx_const const
  | Dx_execute ->
    let* script =
      eval_pop_arg ~env ~range:node.range |> Result.bind @~ extract_dx_sequent
    in
    emit_content_node ~env ~range:node.range @@ T.Datalog_script [script]
  | Current_tree ->
    let* uri = get_current_uri ~env ~range:node.range in
    emit_content_node ~env ~range:node.range @@ T.Uri uri

and eval_var ~env ~range (x : string) : Value.t res =
  match String_map.find_opt x env.lex_env with
  | Some v -> focus ~env ?range v
  | None ->
    let unbound_variable = x in
    let loc = range in
    error @@ Diagnostic.createf Error ~code:Unbound_variable ""

and focus ~env ?range = function
  | Clo (rho, xs, body) -> focus_clo ~env ?range rho xs body
  | Content content -> begin
    let* v = process_tape ~env in
    match v with
    | Content content' ->
      ok @@ Value.Content (T.concat_compressed_content content content')
    | value -> ok value
  end
  | ( Sym _ | Obj _ | Dx_prop _ | Dx_sequent _ | Dx_query _ | Dx_var _
    | Dx_const _ ) as v -> begin
    let* c = process_tape ~env in
    match c with
    | Content content when T.strip_whitespace content = T.Content [] -> ok v
    | v' ->
      let expected = [] in
      let got = None in
      let loc = range in
      error
      @@ Diagnostic.createf Error ~code:Type_error
           "Expected solitary node but got %a / %a" Value.pp v Value.pp v'
  end

and focus_clo ~env ?range rho (xs : string option binding list) body =
  match xs with
  | [] ->
    Result.bind
      (eval_tape ~env:{env with lex_env = rho} body)
      (focus ~env ?range)
  | (info, y) :: ys -> begin
    match pop_arg_opt ~env with
    | Some arg ->
      let* yval =
        match info with
        | Strict -> eval_tape ~env arg.value
        | Lazy -> ok @@ Value.Clo (env.lex_env, [(Strict, None)], arg.value)
      in
      let rhoy =
        match y with Some y -> String_map.add y yval rho | None -> rho
      in
      focus_clo ~env ?range rhoy ys body
    | None -> begin
      let* c = process_tape ~env in
      match c with
      | Content nodes when T.strip_whitespace nodes = T.Content [] ->
        ok @@ Value.Clo (rho, xs, body)
      | _ ->
        let loc = range in
        error
        @@ Diagnostic.createf Error ~code:Missing_argument
             "Expected %i additional arguments" (List.length xs)
    end
  end

and emit_content_nodes ~env ~range content =
  focus ~env ?range @@ Content (T.Content (T.compress_nodes content))

and emit_content_node ~env ~range content : _ res =
  emit_content_nodes ~env ~range [content]

and eval_tree_inner ~env ?(uri : URI.t option) (syn : Syn.t) :
    T.content T.article res =
  let attribution_is_author attr =
    match T.(attr.role) with T.Author -> true | _ -> false
  in
  let outer_frontmatter = env.frontmatter.contents in
  let attributions =
    List.filter attribution_is_author outer_frontmatter.attributions
  in
  let frontmatter =
    T.default_frontmatter ?uri ~attributions
      ?source_path:outer_frontmatter.source_path ~dates:outer_frontmatter.dates
      ()
  in
  let env = {env with frontmatter = ref frontmatter} in
  let* mainmatter =
    let* value = eval_tape ~env syn in
    extract_content {value; range = None}
  in
  let frontmatter = env.frontmatter.contents in
  let backmatter =
    match uri with Some uri -> default_backmatter ~uri | None -> Content []
  in
  ok T.{frontmatter; mainmatter; backmatter}

let empty_result = {articles = []; jobs = []}

let eval_tree ~(config : Config.t) ~(uri : URI.t) ~(source_path : string option)
    (tree : Syn.t) : eval_result res =
  let fm = T.default_frontmatter ~uri ?source_path () in
  let env = initial_eval_env config (ref fm) in
  let* main = eval_tree_inner ~env ~uri tree in
  let side = env.emitted_trees |> Stack.to_seq |> List.of_seq in
  let jobs = env.jobs |> Stack.to_seq |> List.of_seq in
  ok {articles = main :: side; jobs}
