(** Org mode（.org）解析器实现（由静态格式插件 Org_format 包装）。

    支持：
    - UTF-8 / UTF-16LE / UTF-16BE
    - `#+TITLE:` / `#+AUTHOR:` 元数据
    - `*` / `**` / … 标题生成章节与目录层级（清理 TODO 关键字、优先级、标签）
    - 段落与中文软换行合并、列表（含复选框）、Org 表格、分隔线
    - `#+BEGIN_SRC` / `EXAMPLE` / `VERSE` / `QUOTE` / `CENTER` / `COMMENT` 块
    - 跳过 PROPERTIES/LOGBOOK 抽屉、SCHEDULED/DEADLINE/CLOSED 计划行与注释
    - `[[target][description]]` / `[[target]]` 链接与本地 `file:` 图片显示 *)
val parse : string -> (Book_format.document, string) result
