let parents : (Vertex.t, Vertex.t) Hashtbl.t = Hashtbl.create 1000
let sizes : (Vertex.t, int) Hashtbl.t = Hashtbl.create 1000

let rec canonise vtx =
  match Hashtbl.find_opt parents vtx with
  | None -> vtx
  | Some vtx' -> canonise vtx'

let find vtx =
  let pc_vtx = ref vtx in
  let vtx = canonise vtx in
  let temp = ref !pc_vtx in
  while !pc_vtx != vtx do
    temp := Option.value ~default: !pc_vtx @@ Hashtbl.find_opt parents !pc_vtx;
    Hashtbl.replace parents !pc_vtx vtx;
    pc_vtx := !temp
  done;
  !temp

let size vtx =
  match Hashtbl.find_opt sizes vtx with
  | None -> 0
  | Some s -> s

let identify vtx1 vtx2 =
  let root1 = find vtx1 in
  let root2 = find vtx2 in
  if root1 = root2 then ()
  else if size root1 < size root2 then
    begin
      Hashtbl.replace parents root1 root2;
      Hashtbl.replace sizes root2 (size root2 + size root1)
    end
  else
    begin
      Hashtbl.replace parents root2 root1;
      Hashtbl.replace sizes root1 (size root1 + size root2)
    end
