(** 将具体 PDF 后端适配为 [Book_format.fixed_document]。 *)

val open_with :
  ?password:string -> (module Pdf_backend.S) -> string ->
  (Book_format.fixed_document, string) result
(** 使用给定后端打开 PDF 文件并构造固定版式文档。
    打开失败或读取页面元数据失败时返回 [Error]，已打开的后端文档会被关闭。 *)
