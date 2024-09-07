open Query

open Locally_nameless(Global_name)

let has_taxon taxon =
  let module T = Xml_tree in
  rel Edges Incoming Rel.taxa (Vertex (T.Content_vertex (T.Content [T.Text taxon])))

let context addr =
  rel Edges Incoming Rel.transclusion addr

let backlinks addr =
  rel Edges Incoming Rel.links addr

let related addr =
  isect
    [
      rel Edges Outgoing Rel.links addr;
      complement @@ pred Pred.references
    ]

let contributions addr =
  union
    [
      rel Edges Incoming Rel.authors addr;
      rel Edges Incoming Rel.contributors addr
    ]

let tree_under x =
  rel Paths Outgoing Rel.transclusion x

let references addr =
  isect
    [
      union_fam_rel (tree_under addr) Edges Outgoing Rel.links;
      pred Pred.references
    ]
