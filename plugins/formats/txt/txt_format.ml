(** TXT 静态格式插件。 *)

let name = "txt"
let version = "1.0.0"
let description = "Plain text (TXT) e-book parser"
let extensions = [".txt"]

let parse = Txt_parser.parse
