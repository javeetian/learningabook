(** Markdown（MD）静态格式插件。 *)

let name = "md"
let version = "1.0.0"
let description = "Markdown (MD) document parser"
let extensions = [".md"; ".markdown"; ".mdown"]

let parse = Md_parser.parse
