(** CBR（RAR 图片包）静态固定版式插件：通过外部 7-Zip 解包。 *)

let name = "cbr"
let version = "1.0.0"
let description = "Comic Book RAR (CBR) image-page parser (7-Zip)"
let extensions = [".cbr"]

let open_document ?password:_ (path : string)
    : (Book_format.fixed_document, string) result =
  Cbr_parser.open_document path

let probe_open ?password:_ (path : string) : (unit, string) result =
  match open_document path with
  | Ok fd ->
      (try fd.Book_format.fd_close () with _ -> ());
      Ok ()
  | Error msg -> Error msg
