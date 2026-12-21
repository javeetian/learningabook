(** EPUB 解析实现（由静态格式插件 Epub_format 包装）。

    EPUB 3 规范的核心解析流程：
    1. 解压 ZIP → 找到 META-INF/container.xml → 定位 content.opf
    2. 解析 content.opf → 提取元数据（书名、作者）和 spine（阅读顺序）
    3. 按 spine 顺序加载每个 XHTML 文件
    4. 提取纯文本段落

    返回值使用 Book_format 的统一文档模型。 *)
val parse : string -> (Book_format.document, string) result
