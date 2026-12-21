(** RTF 静态格式插件。 *)

let name = "rtf"
let version = "1.0.0"
let description = "Rich Text Format (RTF) e-book parser"
let extensions = [".rtf"]

let parse = Rtf_parser.parse
