(** CBZ（ZIP 图片包）静态固定版式插件。 *)

let name = "cbz"
let version = "1.0.0"
let description = "Comic Book ZIP (CBZ) image-page parser"
let extensions = [".cbz"]

let open_document ?password:_ (path : string)
    : (Book_format.fixed_document, string) result =
  Cbz_parser.open_document path
