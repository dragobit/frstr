open Forester_core
open Forester_compiler
open Forester_frontend

module Store = Irmin_defs
open Store

module S = Algaeff.Sequencer.Make(struct
  type t = Eio.Fs.dir_ty Eio.Path.t
end)

type status = Changed | Unchanged [@@deriving ord]

module Path_sequencer = struct
  module S = Algaeff.Sequencer.Make(struct
    type t = Eio.Fs.dir_ty Eio.Path.t
  end)

  include S

  let rec process_file fp =
    if Eio.Path.is_directory fp then process_dir fp
    else
      Eio.Path.split fp
      |> Option.iter @@
        fun (_, basename) ->
          if Filename.extension basename = ".tree"
            && (not @@ String.starts_with ~prefix: "." basename) then yield fp

  and process_dir dir =
    try
      Eio.Path.read_dir dir
      |> List.iter @@ fun fp -> process_file Eio.Path.(dir / fp)
    with
      | Eio.Io (Eio.Fs.E (Permission_denied _), _) -> ()

  let scan_directories dirs =
    S.run @@ fun () -> dirs |> List.iter @@ fun fp -> process_dir fp
end

module Oper = Graph.Oper.Make(Graph.Builder.I(Import_graph))

let rec process_file fp =
  if Eio.Path.is_directory fp then process_dir fp
  else
    Eio.Path.split fp
    |> Option.iter @@
      fun (_, basename) ->
        if Filename.extension basename = ".tree"
          && (not @@ String.starts_with ~prefix: "." basename) then S.yield fp

and process_dir dir =
  try
    Eio.Path.read_dir dir
    |> List.iter @@ fun fp -> process_file Eio.Path.(dir / fp)
  with
    | Eio.Io (Eio.Fs.E (Permission_denied _), _) -> ()

let scan_directories dirs =
  S.run @@ fun () -> dirs |> List.iter @@ fun fp -> process_dir fp

let addr_of_path_exn segments =
  List.rev segments |> List.hd |> fun str -> Addr.user_addr str

let addr_of_path_opt segments =
  match segments with
  | [] -> None
  | segs -> List.rev segs |> List.hd |> fun str -> Some (Addr.user_addr str)

let addr_of_fs_path : Eio.Fs.dir_ty Eio.Path.t -> addr = fun path ->
    match Eio.Path.split path with
    | None ->
      Reporter.fatalf
        Internal_error
        "could not make addres from path %a because splitting the path failed."
        Eio.Path.pp
        path
    | Some (_, base) -> Addr.user_addr (Filename.chop_extension base)

(* HACK: *)
let store_path_of_addr addr = ["inputs"; Format.asprintf "%a" pp_addr addr]

let store_path_of_content : forest_content -> Store.Path.t = function
  | Input tree ->
    (
      match tree.addr with
      | Some addr -> ["inputs"; addr]
      | None -> Reporter.fatalf Internal_error "tree has no address"
    )
  | Output article ->
    (
      match article with
      | { frontmatter = { addr; _ }; _ } ->
        ["outputs"; Format.asprintf "%a" pp_addr addr]
    )

let pp_store_path ppf segments =
  let pp_sep ppf () = Format.fprintf ppf "/@" in
  Format.fprintf
    ppf
    "%a"
    Format.(pp_print_list ~pp_sep pp_print_string)
    segments

let pp_path = Eio.Path.pp

let has_tree_changed (tree : Code.tree) cache =
  (*
  let addr =
    match tree with
    | { source_path; addr = Some str; code } -> Addr.user_addr str
    | _ -> Reporter.fatalf Internal_error "tree has no addr"
  in
  *)
  let fresh_hash = Store.Backend.Contents.Hash.hash @@ Input tree in
  let store_path = store_path_of_content (Input tree) in
  match Store.hash cache store_path with
  | Some stored_hash -> if stored_hash = fresh_hash then Unchanged else Changed
  | None -> Changed

let compare_addr = Addr.compare

type stat_addr = status * addr [@@deriving ord]

let partition_by_status l =
  let rec part left right = function
    | [] -> (List.rev left, List.rev right)
    | x :: l ->
      (
        match x with
        | Changed, v -> part (v :: left) right l
        | Unchanged, v -> part left (v :: right) l
      )
  in
  part [] [] l

let get_status path cache =
  (* let store_path = path |> addr_of_fs_path |> store_path_of_addr in *)
  let contents = Eio.Path.load path in
  let code =
    match Parse.parse_string contents with
    | Error _ ->
      Reporter.fatalf Parse_error "failed to parse tree at %a" pp_path path
    | Ok code -> code
  in
  let source_path = Option.map Unix.realpath @@ Eio.Path.native path in
  let addr =
    match Eio.Path.split path with
    | None -> None
    | Some (_, base) -> Some (Filename.chop_extension base)
  in
  let tree = Code.{ source_path; addr; code } in
  (has_tree_changed tree cache, tree)

let has_file_changed path cache = get_status path cache |> fst

let set_input tree cache =
  let v = Input tree in
  let path = store_path_of_content v in
  Store.set ~info: (info "") cache path v

let get_input (addr : addr) cache =
  let path = ["inputs"; Format.asprintf "%a" pp_addr addr] in
  Store.get cache path
  |> function
  | Input v -> v
  | Output _ ->
    Reporter.fatalf
      Internal_error
      "got output when looking up store path %a. This should never happen! \
         There is a bug in the code which stores outputs!"
      pp_store_path
      path

let get_input_opt (addr : addr) cache =
  let path = ["inputs"; Format.asprintf "%a" pp_addr addr] in
  Store.find cache path |> function Some (Input v) -> Some v | _ -> None

let update_input path cache =
  match get_status path cache with
  | Unchanged, _ -> Ok ()
  | Changed, tree ->
    Reporter.tracef
      "when updating %a"
      pp_store_path
      (store_path_of_content (Input tree)) @@
      fun () -> set_input tree cache

let get_output (addr : addr) cache =
  let path = ["outputs"; Format.asprintf "%a" pp_addr addr] in
  Store.get cache path
  |> function
  | Output a -> a
  | Input _ ->
    Reporter.fatalf
      Internal_error
      "got input when looking up store path %a. This should never happen! \
         There is a bug in the code which stores inputs!"
      pp_store_path
      path

let get_output_opt (addr : addr) cache =
  let path = ["outputs"; Format.asprintf "%a" pp_addr addr] in
  Store.find cache path |> function Some (Output a) -> Some a | _ -> None

let set_output (tree : Xml_tree.content Xml_tree.article) cache =
  match tree with
  | { frontmatter = { addr; _ }; _ } ->
    let path = ["outputs"; Format.asprintf "%a" pp_addr addr] in
    Store.set
      ~info: (Irmin_defs.info "Todo: commit info for store access")
      cache
      path
      (Output tree)

let set_output_map map cache =
  Addr_map.iter
    (
      fun _ xml ->
        let _ = set_output xml cache in
        ()
    )
    map

let get_outputs
    (cache : Irmin_defs.Store.t)
    : Xml_tree.content Xml_tree.article Addr_map.t
  =
  let open Irmin_defs in
  let path = ["outputs"] in
  let tree = Store.find_tree cache path in
  let fold tree =
    let contents path c acc =
      let addr = path |> addr_of_path_exn in
      let content =
        c
        |> function
        | Output content -> Some content
        | Input _ ->
          Reporter.emitf
            Internal_error
            "got input when looking up path %a. This should never hhappen."
            pp_store_path
            path;
          None
      in
      match content with Some c -> Addr_map.add addr c acc | None -> acc
    in
    Store.Tree.fold ~order: `Sorted ~contents tree Addr_map.empty
  in
  match tree with Some tree -> fold tree | None -> Addr_map.empty

let completions (cache : Irmin_defs.Store.t) =
  let open Irmin_defs in
  let path = ["outputs"] in
  let tree = Store.find_tree cache path in
  let fold tree =
    let contents path _ acc =
      match Store.Path.rdecons path with
      | None -> acc
      | Some (_, step) -> step :: acc
    in
    Store.Tree.fold ~order: `Sorted ~contents tree []
  in
  match tree with Some tree -> fold tree | None -> []

let codes cache dirs =
  let addrs =
    Path_sequencer.scan_directories dirs
    |> List.of_seq
    |> List.map addr_of_fs_path
  in
  List.fold_right
    (
      fun addr (acc : Code.tree list) ->
        match Store.find cache (store_path_of_addr addr) with
        | Some (Input content) -> content :: acc
        | None -> acc
        | _ -> acc
    )
    addrs
    []

let update_inputs cache =
  let to_either = function
    | Ok a -> Either.Right a
    | Error e -> Either.Left e
  in
  fun dirs ->
    Reporter.tracef "when updating cache" @@
      fun () ->
        scan_directories dirs |> List.of_seq
        |> List.map (fun p -> update_input p cache)
        |> List.partition_map to_either
        |> fun (errs, _) -> match errs with [] -> Ok () | _ :: _ -> Error errs

let status dirs cache : (status * Code.tree) list =
  scan_directories dirs |> List.of_seq
  |> List.map (fun path -> get_status path cache)

let changed_trees trees cache =
  trees
  |> List.filter_map
    (
      fun tree ->
        let status = has_tree_changed tree cache in
        match status with Changed -> Some tree | Unchanged -> None
    )

let read_changed_trees dirs cache =
  status dirs cache
  |> List.filter_map
    (
      function
      | Changed, tree -> Some tree
      | Unchanged, _ -> None
    )

(* Returns the set of dependents of addr, including addr*)
let dependents addr graph =
  Import_graph.fold_succ Addr_set.add graph addr (Addr_set.singleton addr)

(* TODO: Take a long hard look at this.*)
let trees_to_reevaluate dirs cache =
  let trees, tree_map =
    List.fold_right
      (
        fun ((_, tree) as stat) (changed, map) ->
          let map =
            match tree with
            | Code.{ addr = Some a; _; } ->
              Addr_map.add (Addr.user_addr a) tree map
            | _ -> map
          in
          let list = stat :: changed in
          (list, map)
      )
      (status dirs cache)
      ([], Addr_map.empty)
  in
  let dependency_graph =
    Import_graph.build (trees |> List.map snd)
    |> Oper.transitive_closure
  in
  let changed_trees =
    trees
    |> List.filter_map
      (
        fun (status, tree) ->
          match status with Changed -> Some tree | _ -> None
      )
  in
  List.fold_left
    (
      fun _ tree ->
        let addr = Option.map Addr.user_addr Code.(tree.addr) in
        let deps =
          Option.map (fun addr -> dependents addr dependency_graph) addr
        in
        match deps with
        | Some deps ->
          Addr_map.filter (fun addr _ -> Addr_set.mem addr deps) tree_map
        | None -> Addr_map.empty
    )
    Addr_map.empty
    changed_trees

(* TODO: Here I would need to look up the set of trees with queries that match
   an addr in `reval`.
*)
let trees_to_rerender dirs store =
  let _ = trees_to_reevaluate dirs store in
  Addr_set.empty

let setup ~env =
  let cache_path = Eio.Path.(env#cwd / "build") in
  let clock = Eio.Stdenv.clock env in
  let cache_config = Irmin_fs_unix.conf ~path: cache_path ~clock in
  let repo = Irmin_defs.Store.Backend.Repo.v cache_config in
  Irmin_defs.Store.main repo
