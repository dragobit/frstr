(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

open Forester_core
open Forester_compiler

open struct
  module L = Lsp.Types

  let pp_path = Resolver.Scope.pp_path
  let ( let* ) = Option.bind
end

let compute (params : L.DocumentSymbolParams.t) :
    [> `DocumentSymbol of L.DocumentSymbol.t list] option =
  let uri = params.textDocument.uri in
  let Lsp_state.{forest; _} = Lsp_state.get () in
  match
    State.get_code forest
    @@ URI_scheme.lsp_uri_to_uri ~base:forest.config.url uri
  with
  | None -> assert false
  | Some {nodes; _} ->
    let symbols : L.DocumentSymbol.t list =
      let@ {range; value} = List.filter_map @~ nodes in
      let open Code in
      let* range = Option.map Lsp_shims.lsp_range_of_range range in
      let selectionRange = range in
      match value with
      | Subtree (addr, _) ->
        let name = Option.value ~default:"anonymous" addr in
        (* TODO: What should the symbol kind of a subtree be? *)
        Option.some
        @@ L.DocumentSymbol.create ~name ~range ~selectionRange ~kind:Namespace
             ()
      | Object {self; _} ->
        let name = Option.value ~default:"anonymous" self in
        Option.some
        @@ L.DocumentSymbol.create ~name ~range ~selectionRange ~kind:Object ()
      | Def (name, _, _) ->
        let name = Format.asprintf "%a" pp_path name in
        Option.some
        @@ L.DocumentSymbol.create ~name ~range ~selectionRange ~kind:Function
             ()
      | Namespace (name, _) ->
        let name = Format.asprintf "%a" pp_path name in
        Option.some
        @@ L.DocumentSymbol.create ~name ~range ~selectionRange ~kind:Namespace
             ()
      | Ident path ->
        let name = Format.asprintf "%a" pp_path path in
        Option.some
        @@ L.DocumentSymbol.create ~name ~range ~selectionRange
             ~kind:Constructor ()
      | Let (path, _, _) ->
        let name = Format.asprintf "%a" pp_path path in
        Option.some
        @@ L.DocumentSymbol.create ~name ~range ~selectionRange
             ~kind:Constructor ()
      | Xml_ident (pfx, ident) ->
        let name =
          match pfx with
          | None -> Format.asprintf "<%s>" ident
          | Some pfx -> Format.asprintf "<%s:%s>" pfx ident
        in
        Option.some
        @@ L.DocumentSymbol.create ~name ~range ~selectionRange
             ~kind:Constructor ()
      | Hash_ident _ ->
        Option.some
        @@ L.DocumentSymbol.create ~name:"(hash)" ~range ~selectionRange
             ~kind:Constant ()
      | Text _ | Verbatim _
      | Group (_, _)
      | Math (_, _)
      | Open _ | Scope _
      | Put (_, _)
      | Default (_, _)
      | Get _
      | Fun (_, _)
      | Patch _
      | Call (_, _)
      | Import (_, _)
      | Decl_xmlns (_, _)
      | Alloc _
      | Dx_sequent (_, _)
      | Dx_query (_, _, _)
      | Dx_prop (_, _)
      | Dx_var _ | Dx_const_content _ | Dx_const_uri _ | Comment _ | Error _ ->
        None
    in
    Some (`DocumentSymbol symbols)
