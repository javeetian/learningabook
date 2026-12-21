(** RTF 解析器实现（由静态格式插件 Rtf_format 包装）。

    支持：
    - 分组/控制字/控制符号、`\uN` Unicode 转义（含代理对与 `\ucN` 跳过）
    - `\ansicpg` / 字体字符集代码页（通过系统代码页转换 UTF-8，支持 GBK/CP936、CP1251 等）
    - `\info` 书名/作者元数据（全 `?` 等丢失内容时回退文件名）
    - 标题样式 `\sN` / `\outlinelevelN` 生成章节与目录层级
    - 段落、换行、特殊符号、表格（`\trowd`/`\cell`/`\row`）
    - 内嵌图片 `\pict`（JPEG/PNG hex 或 `\binN`）提取到临时文件
    - 忽略字体表、样式表、颜色表、页眉页脚等非正文目标 *)
val parse : string -> (Book_format.document, string) result
