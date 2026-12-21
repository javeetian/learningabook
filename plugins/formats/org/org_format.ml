(** Emacs Org mode（.org）静态格式插件。 *)

let name = "org"
let version = "1.0.0"
let description = "Emacs Org mode document parser"
let extensions = [".org"]

let parse = Org_parser.parse
