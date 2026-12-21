(** MOBI / AZW / KF8 静态格式插件。 *)

let name = "mobi"
let version = "1.0.0"
let description = "MOBI / AZW / KF8 e-book parser (PalmDOC / MOBI)"
let extensions = [".mobi"; ".azw"; ".azw3"; ".kf8"; ".prc"]

let parse = Mobi_parser.parse
