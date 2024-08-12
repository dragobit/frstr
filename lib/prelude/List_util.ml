let nub xs =
  let rec loop acc =
    function
    | [] -> List.rev acc
    | x::xs ->
      if List.mem x acc then
        loop acc xs
      else
        loop (x :: acc) xs
  in
  loop [] xs