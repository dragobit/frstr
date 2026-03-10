(*
 * SPDX-FileCopyrightText: 2024 The Forester Project Contributors
 *
 * SPDX-License-Identifier: GPL-3.0-or-later
 *)

{
  open Forester_prelude

  type mode = Main | Ident_init | Ident_fragments | Verbatim of string * Buffer.t
  let mode_stack = Stack.of_seq @@ List.to_seq [Main]

  let push_mode mode = Stack.push mode mode_stack
  let drop_mode () = Stack.drop mode_stack
  let set_mode mode = drop_mode(); push_mode mode
  let push_verbatim_mode herald = push_mode @@ Verbatim (herald, Buffer.create 2000)

  exception SyntaxError of string

  let raise_err lexbuf = raise @@ SyntaxError (Lexing.lexeme lexbuf)
}

let digit = ['0'-'9']
let alpha = ['a'-'z' 'A'-'Z']

let special_name = ['\\' ',' '"' '`' '_' ';' '#' '{' '}' '[' ']' ' ' '|']
let simple_name = (alpha | digit | '-')*

let xml_base_ident = (alpha) (alpha | digit | '-' | '_')*
let xml_qname = (xml_base_ident ':' xml_base_ident) | xml_base_ident
let wschar = [' ' '\t']
let newline = ['\r' '\n'] | "\r\n"
let newline_followed_by_ws = (newline) (wschar)*
let text = [^' ' '%' '#' '\\' '{' '}' '[' ']' '(' ')' '\r' '\n']+
let verbatim_herald = [^' ' '\t' '\r' '\n' '|']+

rule token = parse
  | "\\" { push_mode Ident_init; [] }
  | "%" { comment lexbuf }
  | "##{" { [Tokens.HASH_HASH_LBRACE] }
  | "#{" { [Tokens.HASH_LBRACE] }
  | "'" { [Tokens.TICK] }
  | '@' { [Tokens.AT_SIGN] }
  | "-:" { [Tokens.DX_ENTAILED] }
  | "#" { [Tokens.HASH] }
  | '#' (simple_name as name) { [Tokens.HASH_IDENT name] }
  | '?' (simple_name as name) { [Tokens.DX_VAR name] }
  | '{' { [Tokens.LBRACE] }
  | '}' { [Tokens.RBRACE] }
  | '[' { [Tokens.LSQUARE] }
  | ']' { [Tokens.RSQUARE] }
  | '(' { [Tokens.LPAREN] }
  | ')' { [Tokens.RPAREN] }
  | text as str { [Tokens.TEXT str] }
  | wschar+ as str { [Tokens.WHITESPACE str] }
  | newline as str { Lexing.new_line lexbuf; [Tokens.WHITESPACE str] }
  | eof { [Tokens.EOF] }
  | _ { raise_err lexbuf }

and ident_init = parse
  | "verb" (verbatim_herald as herald) '|' { drop_mode (); push_verbatim_mode herald; [] }
  | "startverb" { drop_mode (); push_verbatim_mode "\\stopverb"; [] }
  | "scope" { drop_mode (); [Tokens.SCOPE] }
  | "put" { drop_mode (); [Tokens.PUT] }
  | "put?" { drop_mode (); [Tokens.DEFAULT] }
  | "get" { drop_mode (); [Tokens.GET] }
  | "import" { drop_mode (); [Tokens.IMPORT] }
  | "export" { drop_mode (); [Tokens.EXPORT] }
  | "namespace" { drop_mode (); [Tokens.NAMESPACE] }
  | "open" { drop_mode (); [Tokens.OPEN] }
  | "def" { drop_mode (); [Tokens.DEF] }
  | "alloc" { drop_mode (); [Tokens.ALLOC] }
  | "let" { drop_mode (); [Tokens.LET] }
  | "fun" { drop_mode (); [Tokens.FUN] }
  | "subtree" { drop_mode (); [Tokens.SUBTREE] }
  | "object" { drop_mode (); [Tokens.OBJECT] }
  | "patch" { drop_mode (); [Tokens.PATCH] }
  | "call" { drop_mode (); [Tokens.CALL] }
  | "datalog" { drop_mode (); [Tokens.DATALOG] }
  | "<" (xml_base_ident as prefix) ':' (xml_base_ident as uname) ">" { drop_mode (); [XML_ELT_IDENT (Some prefix, uname)] }
  | "<" (xml_base_ident as uname) ">" { drop_mode (); [XML_ELT_IDENT (None, uname)] }
  | "xmlns:" (xml_base_ident as str) { drop_mode (); [DECL_XMLNS str] }
  | "%" { drop_mode (); [Tokens.TEXT "%"] }
  | (simple_name as s) "/" { set_mode Ident_fragments; [Tokens.IDENT s; Tokens.SLASH] }
  | simple_name as s { drop_mode (); [Tokens.IDENT s] }
  | special_name as c { drop_mode (); [Tokens.IDENT (String.make 1 c)] }
  | newline { drop_mode (); Lexing.new_line lexbuf; raise_err lexbuf }
  | _ { raise_err lexbuf }

and ident_fragments = parse
  | (simple_name as s) "/" { [Tokens.IDENT s; Tokens.SLASH] }
  | simple_name as s { drop_mode (); [Tokens.IDENT s] }
  | newline { drop_mode (); Lexing.new_line lexbuf; raise_err lexbuf }
  | _ { raise_err lexbuf }

and comment = parse
  | newline_followed_by_ws { Lexing.new_line lexbuf; token lexbuf }
  | eof { [Tokens.EOF] }
  | _ { comment lexbuf }

and verbatim herald buffer = parse
  | newline as c
    {
      Lexing.new_line lexbuf;
      Buffer.add_string buffer c;
      []
    }
  | _ as c
    {
      Buffer.add_char buffer c;
      let buff_len = Buffer.length buffer in
      let herald_len = String.length herald in
      let offset = buff_len - herald_len in
      if offset >= 0 && Buffer.sub buffer offset herald_len = herald then
        let text =
          String_util.trim_trailing_whitespace @@
          String_util.trim_newlines @@
          Buffer.sub buffer 0 offset
        in
        drop_mode ();
        [Tokens.VERBATIM text]
      else
        []
    }
