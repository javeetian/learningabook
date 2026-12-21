(** Markdown（MD）解析器实现（由静态格式插件 Md_format 包装）。

    支持：
    - UTF-8 / UTF-16LE / UTF-16BE 解码
    - YAML front matter（title / author）
    - ATX 标题（#..######）与 Setext 标题（=== / ---）分章与目录层级
    - 段落、软换行、列表（有序/无序）、引用、围栏代码块、分隔线
    - GFM 表格、行内代码、粗体/斜体/删除线、链接、转义字符、实体
    - 本地图片、data: base64 图片与引用式图片 `![alt][id]` / 引用定义 *)
val parse : string -> (Book_format.document, string) result
