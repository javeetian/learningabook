(** PDF 静态格式插件：基于 PDFium 后端实现 Book_format.FIXED_PARSER。 *)

let name = "pdf"
let version = "1.0.0"
let description = "PDF document parser (PDFium backend)"
let extensions = [".pdf"]

let open_document ?(password = "") (path : string)
    : (Book_format.fixed_document, string) result =
  Pdf_parser.open_with ~password (module Pdf_backend_pdfium) path

let probe_open ?(password = "") (path : string) : (unit, string) result =
  Pdf_backend_pdfium.probe_document ~password path
