(** This module provides the completion callback for the linenoise REPL *)

let rec drop k xs =
  match k with
  | 0 -> xs
  | k -> ( match xs with [] -> failwith "drop" | _ :: ys -> drop (k - 1) ys)

let last l = List.hd (drop (List.length l - 1) l)

module Trie = struct
  let implode cl = String.concat "" (List.map (String.make 1) cl)

  let explode s =
    let rec exp i l = if i < 0 then l else exp (i - 1) (s.[i] :: l) in
    exp (String.length s - 1) []

  type t = Node of bool * (char * t) list

  let empty () = Node (false, [])

  let rec node_of_path path =
    match path with
    | [] -> Node (true, [])
    | x :: [] -> Node (false, [ (x, Node (true, [])) ])
    | x :: xs -> Node (false, [ (x, node_of_path xs) ])

  let rec insert node path =
    match (path, node) with
    | [], Node (_, sub) -> Node (true, sub)
    | x :: xs, Node (isword, sub) ->
        let sub_contains_x = List.exists (fun (c, _) -> c = x) sub in
        let newsub =
          if not sub_contains_x then (x, node_of_path xs) :: sub
          else
            List.map
              (fun (c, n) -> if c = x then (c, insert n xs) else (c, n))
              sub
        in
        Node (isword, newsub)

  let insert_string node kwd = insert node (explode kwd)

  let insert_many_strings tree kwdl =
    let t = ref tree in
    List.iter (fun kwd -> t := insert_string !t kwd) kwdl;
    !t

  let rec subtree node path =
    match (path, node) with
    | [], Node (_, _) -> Some node
    | x :: xs, Node (_, sub) -> (
        let h = List.find_opt (fun (c, _) -> x = c) sub in
        match h with None -> None | Some (_, n) -> subtree n xs)

  let rec flatten_subtree node (acc : char list) : char list list =
    match node with
    | Node (isword, sub) ->
        let sublists =
          List.map (fun (c, n) -> flatten_subtree n (acc @ [ c ])) sub
        in
        let flattened_sublists = List.flatten sublists in
        if isword then acc :: flattened_sublists else flattened_sublists

  let gen_completions node kwd =
    let path = explode kwd in
    let x = subtree node path in
    match x with
    | None -> []
    | Some x -> flatten_subtree x [] |> List.map implode
end

(* Very dumb context sensitive completion. Check the number of words in the
   line and either complete for the command or for an adress. As the command
   grammar grows, this might become inadquate. *)
type completions = { commands : Trie.t; addrs : Trie.t }

let hints_callback tree line =
  if line = "" then None
  else
    let words = String.split_on_char ' ' line in
    let last_word = words |> List.map String.trim |> last in
    let hint trie color =
      Trie.gen_completions trie last_word |> fun x ->
      match x with [] -> None | x :: _ -> Some (x, color, true)
    in
    if last_word <> "" && List.length words < 2 then
      hint !tree.commands LNoise.Green
    else hint !tree.addrs LNoise.Blue

let completion_callback tree line_so_far ln_completions =
  if line_so_far <> "" then
    let words = String.split_on_char ' ' line_so_far in
    let last_word = words |> List.map String.trim |> last in
    let add_compl trie =
      Trie.gen_completions trie last_word
      |> List.map (fun x -> line_so_far ^ x)
      |> List.iter (LNoise.add_completion ln_completions)
    in
    if last_word <> "" && List.length words < 2 then add_compl !tree.commands
    else add_compl !tree.addrs
