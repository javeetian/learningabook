(** MOBI / AZW / KF8 解析器实现（由静态格式插件 Mobi_format 包装）。

    返回 Book_format 统一文档模型；支持 MOBI 6 与 KF8/AZW3。 *)
val parse : string -> (Book_format.document, string) result
