(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors AND The RedPRL Development Team
 *
 * SPDX-License-Identifier: GPL-3.0-or-later OR Apache-2.0 WITH LLVM-exception
 *
 *)

module L = Lsp.Types

module Loc = struct
  let lsp_pos_of_pos (pos : Asai.Range.position) =
    L.Position.create
      ~line: (pos.line_num - 1)
      ~character: (pos.offset - pos.start_of_line)

  let pos_of_lsp_pos
      (doc : L.TextDocumentItem.t)
      ({ character; line; } as pos: L.Position.t)
      : Asai.Range.position
    =
    let source = `File (L.DocumentUri.to_path doc.uri) in
    let line_num = line + 1 in
    let offset = character in
    let start_of_line = 0 in
    { source; offset; start_of_line; line_num }

  let _ =
    let doc : L.TextDocumentItem.t =
      {
        languageId = "forester";
        text = {|line 1 asdfasdfadfs
line 2 -0i-0i-s0if-as fsdfasdf
line 3                   ^26
          |};
        uri = Lsp.Uri.of_path "/home/kento/ocaml-forester/trees/demo.tree";
        version = 1;
      }
    in
    let pos : L.Position.t = { character = 26; line = 2 } in
    let roundtrip = pos_of_lsp_pos doc pos |> lsp_pos_of_pos in
    Format.printf "%a\n" Yojson.Safe.pp (L.Position.yojson_of_t pos);
    Format.printf "%a\n" Yojson.Safe.pp (L.Position.yojson_of_t roundtrip);
    assert (roundtrip = pos)

  let lsp_range_of_range (r : Asai.Range.t option) =
    match r with
    | Some r ->
      let (start, stop) =
        match Asai.Range.view r with
        | `Range (start, stop) -> start, stop
        | `End_of_file pos -> pos, pos
      in
      L.Range.create
        ~start: (lsp_pos_of_pos start)
        ~end_: (lsp_pos_of_pos stop)
    | None ->
      (* When we have a message without a location,
         we set it's location to the start of the file,
         as we don't have any better choices. *)
      let start_of_file = L.Position.create ~line: 0 ~character: 0 in
      L.Range.create ~start: start_of_file ~end_: start_of_file

  let range_of_lsp_range (doc : L.TextDocumentItem.t) (r : L.Range.t) =
    match r with
    | { end_; start } ->
      Asai.Range.make (pos_of_lsp_pos doc start, pos_of_lsp_pos doc end_)
end

module Diagnostic = struct
  let lsp_severity_of_severity : Asai.Diagnostic.severity -> L.DiagnosticSeverity.t = function
    | Hint -> Hint
    | Info -> Information
    | Warning -> Warning
    | Error -> Error
    | Bug -> Error
end
