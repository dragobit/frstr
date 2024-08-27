open Forester_core
open Forester_forest
open Forester_frontend

let make_dir ~env dir = Eio.Path.(Eio.Stdenv.fs env / dir)
let make_dirs ~env = List.map (make_dir ~env)

let parse str : (Command.t, Command.error) Result.t =
  let lexbuf = Lexing.from_string str in
  try
    Ok (Parser.main Lexer.token lexbuf)
  with
    | Lexer.Syntax_error tok ->
      (* With the current code structure, the reporter is not able to open
         stdout, so displaying diagnostics fails:
         https://github.com/RedPRL/asai/issues/150
      *)
      Reporter.emitf
        ~loc: (Range.of_lexbuf lexbuf)
        Parse_error
        "unrecognized token %S"
        tok;
      Error (Unknown_command tok)
    | Parser.Error ->
      Reporter.emitf ~loc: (Range.of_lexbuf lexbuf) Parse_error "failed to parse";
      Error (Unknown_command str)

module Make (F: Common.Params) = struct
  module Client = Plain_text_client.Make(F)

  let handle ~input ~env ~renderer =
    let cmd = parse input in
    match cmd with
    | Ok cmd ->
      (
        match cmd with
        | Edit addr ->
          (
            let tree = Cache.get_input_opt addr F.cache in
            match tree with
            | Some tree ->
              Formatter.P.pretty_format @@ Formatter.format_code tree.code
            | None ->
              let err = Command.Tree_not_found addr |> Command.show_error in
              Format.sprintf "%s" err
          )
        | View addr ->
          (
            let tree = Cache.get_output_opt addr F.cache in
            match tree with
            | Some{ mainmatter; _ } ->
              Format.sprintf "%s" (renderer mainmatter)
            | None ->
              let err = Command.Tree_not_found addr |> Command.show_error in
              Format.sprintf "%s" err
          )
        | Json addr ->
          (
            let tree = Cache.get_output_opt addr F.cache in
            match tree with
            | Some{ mainmatter; _ } ->
              Format.sprintf "%s" @@
                Repr.to_json_string
                  ~minify: false
                  Xml_tree.content_t
                  mainmatter
            | None ->
              let err = Command.Tree_not_found addr |> Command.show_error in
              Format.sprintf "%s" err
          )
        | Ui -> "For now, you need to clone https://github.com/kentookura/forester-elm-client and run npm run dev"
        | Help -> String.concat "\n" Server.render_docs
        | Update ->
          let dirs = make_dirs ~env F.config.trees in
          let reval =
            Cache.trees_to_reevaluate dirs F.cache
            |> Addr_map.to_list
            |> List.map snd
            |> Forest_reader.read_trees ~env
          in
          let _ = Cache.update_inputs F.cache dirs in
          let _ = Cache.set_output_map reval F.cache in
          if Addr_map.cardinal reval = 0 then "all trees are up to date."
          else
            Format.asprintf
              "The following trees were updated:\n%a"
              (Format.pp_print_list Format.pp_print_string)
              (
                reval |> Addr_map.to_list
                |> List.map (fun (addr, _) -> Format.asprintf "%a" pp_addr addr)
              )
        | Ls ->
          let map = Cache.get_outputs F.cache in
          let trees =
            Addr_map.fold (fun _ content acc -> content :: acc) map []
          in
          let o =
            trees
            |> List.map
              (
                fun Xml_tree.{ frontmatter = { addr; title; _ }; _ } ->
                  Format.asprintf "[%a] %s" pp_addr addr (renderer title)
              )
          in
          Format.asprintf "%a" (Format.pp_print_list Format.pp_print_string) o
        | New _ -> "TODO"
        | Nop -> ""
        | Quit -> exit 0
      )
    | Error err -> Format.sprintf "%s" (Command.show_error err)

  let rec repl ~env ~renderer =
    let prompt = "forest> " in
    match Eio_unix.run_in_systhread @@ fun () -> LNoise.linenoise prompt with
    | None -> ()
    | Some v ->
      if v = "quit" then exit 0;
      LNoise.history_add v |> ignore;
      LNoise.history_save ~filename: ".foresterHistory" |> ignore;
      handle ~env ~input: v ~renderer |> print_endline;
      repl ~env ~renderer

  let termcode n = "\x1B[" ^ string_of_int n ^ "m"
  let bold str = termcode 1 ^ str
  let green str = termcode 92 ^ str
  let clear str = str ^ termcode 0

  let forester_logo =
    let banner str = str |> bold |> green |> clear in
    let logo =
      [
        {| .-,--'                .           |};
        {|  \|__ ,-. ,-. ,-. ,-. |- ,-. ,-.  |};
        {|   |   | | |   |-' `-. |  |-' |    |};
        {|  `'   `-' '   `-' `-' `' `-' '    |};
      ]
    in
    List.map banner logo

  let greeting =
    let message =
      [{||}; {|The forester server is running on port 8000 |}; {||}]
    in
    List.map (fun str -> str |> clear) message

  let cmds = ["ls"; "view"; "edit"; "quit"]

  let run ~env =
    LNoise.catch_break true;
    let completions =
      let commands =
        Completion.Trie.insert_many_strings (Completion.Trie.empty ()) cmds
      in
      let addrs =
        Completion.Trie.insert_many_strings
          (Completion.Trie.empty ())
          (Cache.completions F.cache)
      in
      ref @@ Completion.{ commands; addrs }
    in
    (* TODO: Context-sensitive completion. *)
    LNoise.set_completion_callback (Completion.completion_callback completions);
    LNoise.set_hints_callback (Completion.hints_callback completions);
    forester_logo |> List.iter print_endline;
    greeting |> List.iter print_endline;
    let tree_dirs = make_dirs ~env Config.Forest_config.(F.config.trees) in
    let _ = Cache.update_inputs F.cache tree_dirs in
    let forest =
      Forest_reader.read_trees ~env @@ Cache.codes F.cache tree_dirs
    in
    let _ = Cache.set_output_map forest F.cache in
    try
      repl ~env ~renderer: Client.string_of_content
    with
      | Sys.Break ->
        print_endline "bye!";
        exit 0
end
