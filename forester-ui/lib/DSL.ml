module X = Forester_core.Xml_tree

type node = X.content X.content_node
type nodes = X.content X.content_node list
type content = X.content

type resource = X.content X.resource
type link = X.content X.link
type img = X.img
type xml_elt = X.content X.xml_elt
type transclusion = X.content X.transclusion

type vertex = X.content X.vertex
type section = X.content X.section

let txt str = X.Text str

let p content = X.Prim (`P, X.Content content)
let ul content = X.Prim (`Ul, X.Content content)
let ol content = X.Prim (`Ol, X.Content content)
let li content = X.Prim (`Li, X.Content content)
let em content = X.Prim (`Em, X.Content content)
let strong content = X.Prim (`Strong, X.Content content)
let code content = X.Prim (`Code, X.Content content)
let blockquote content = X.Prim (`Blockquote, X.Content content)
let pre content = X.Prim (`Pre, X.Content content)
let figure content = X.Prim (`Figure, X.Content content)
let figcaption content = X.Prim (`Figcaption, X.Content content)

let text content = X.Text content
let cdata content = X.CDATA content
let xml_elt content = X.Xml_elt content
let transclude content = X.Transclude content
let contextual_number content = X.Contextual_number content
let results_of_query content = X.Results_of_query content
let section content = X.Section content
let prim p content = X.Prim (p, content)
let katex m content = X.KaTeX (m, content)
let tex_cs content = X.TeX_cs content
let link content = X.Link content
let img content = X.Img content
let resource content = X.Resource content

let content c = X.Content c
