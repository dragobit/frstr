(* open Forester_ui *)
(* open Server *)
(* open Forester_core *)
(* open Addr *)

let () =
  let path =
    "/sklj_asdf-asdf" |> Uri.of_string |> Uri.path |> String.split_on_char '/'
    |> List.filter (fun s -> s <> String.empty)
  in
  path |> List.length |> Format.printf "%i";
  path
  |> function
  | [] -> print_endline "empty"
  | [x] -> print_endline x (* Format.printf "%a" pp_addr (user_addr x) *)
  | "" :: _ -> print_endline "empty "
  | _ :: _ -> print_endline "more than one segment"
