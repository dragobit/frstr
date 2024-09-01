type t = Iri.t option

let t = Repr.option @@ Repr.map Repr.string Iri.of_string Iri.to_string

let pp fmt iri_opt =
  match iri_opt with
  | None -> Format.fprintf fmt "<anon>"
  | Some x -> Iri.pp fmt x

let user_addr ~host str =
  Iri.iri
    ?host
    ~scheme: "forester"
    ~path: (Absolute [str])
    ()

let hash_addr ~host str =
  Iri.iri
    ?host
    ~scheme: "forester"
    ~path: (Absolute ["hash"; str])
    ()

let fresh ~host =
  Iri.iri
    ?host
    ~scheme: "forester"
    ~path: (Absolute ["unstable"; string_of_int (Oo.id object end)])
    ()

let anon = None

let is_anon = function
  | None -> true
  | _ -> false

let compare = compare
let hash = Hashtbl.hash
let equal = ( = )

(* let to_iri addr = addr *)
(**)
(* let from_iri iri = Some iri *)
