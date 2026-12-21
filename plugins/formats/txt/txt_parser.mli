(** 纯文本 TXT 解析器实现（由静态格式插件 Txt_format 包装）。

    支持：
    - 编码检测：UTF-8（BOM/合法性校验）、UTF-16LE/BE（BOM/零字节启发式），
      其它代码页回退 GBK/CP936（Windows 代码页 API 转 UTF-8）
    - 章节识别：中文章节（第…章/节/回，第…卷/部/篇等）、序章/楔子/尾声/后记/番外，
      英文章节（Chapter / Part / Volume / Prologue / Epilogue 等）
    - 空白行分段、中文软换行无空格合并、英文换行按空格合并
    - 无章节标题时按文件名生成单章 *)
val parse : string -> (Book_format.document, string) result
