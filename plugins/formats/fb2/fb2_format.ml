(** FB2（FictionBook 2）静态格式插件。 *)

let name = "fb2"
let version = "1.0.0"
let description = "FictionBook 2 (FB2) XML e-book parser"
let extensions = [".fb2"]

let parse = Fb2_parser.parse
