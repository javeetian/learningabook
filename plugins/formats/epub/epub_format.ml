(** EPUB 静态格式插件：实现 Book_format.PARSER，实际解析由 Epub_parser 完成。 *)

let name = "epub"
let version = "1.0.0"
let description = "EPUB 2/3 e-book parser"
let extensions = [".epub"]

let parse = Epub_parser.parse
