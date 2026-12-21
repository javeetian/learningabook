(** FB2（FictionBook 2）解析器实现（由静态格式插件 Fb2_format 包装）。

    支持：
    - XML 编码识别：UTF-8、UTF-16LE/BE（BOM）、Windows-1251、Windows-1252
    - description/title-info 元数据：书名、作者、封面
    - 嵌套 section 章节与目录层级、标题/段落/副标题/诗歌/引用/表格/脚注
    - <binary> base64 内嵌图片（封面与正文插图）提取到临时文件
    - 其余 body（如 notes/footnotes）合并为附录章节 *)
val parse : string -> (Book_format.document, string) result
