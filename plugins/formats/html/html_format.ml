(** HTML 静态格式插件。 *)

let name = "html"
let version = "1.0.0"
let description = "HTML / XHTML e-book parser"
let extensions = [".html"; ".htm"; ".xhtml"]

let parse = Html_parser.parse
