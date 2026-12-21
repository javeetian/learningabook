(** HTML / XHTML 解析器实现（由静态格式插件 Html_format 包装）。

    支持：
    - 字符集检测：BOM（UTF-8/UTF-16LE/BE）、meta charset / http-equiv，
      UTF-8、UTF-16、GBK/GB2312/GB18030、Big5、Shift-JIS、CP1251/1252 等代码页
    - `<title>` 与 `<meta name="author">` 元数据
    - 标题 `h1`–`h6` 生成章节与目录层级；无标题时单章
    - 段落、换行、列表、引用、表格、实体与内联格式
    - `<img>` 本地相对/绝对路径与 data: base64 图片提取显示
    - 忽略 head/script/style/noscript/svg 等非正文内容 *)
val parse : string -> (Book_format.document, string) result
