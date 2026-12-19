(** EPUB 解析结果 *)
type epub_data = {
  title       : string;
  author      : string;
  chapters    : chapter list;
  total_chars : int;      (* 预估总字符数，用于进度计算 *)
  cover_image : (string * string) option;  (* (扩展名, 图片字节) *)
}

and chapter = {
  c_title   : string;
  c_paragraphs : paragraph list;
  c_depth   : int;       (* NCX/NAV 嵌套深度: 0=顶级, 1+=子章节 *)
  c_is_cover : bool;     (* 是否为封面章节 *)
}

and paragraph = {
  p_text : string;
  p_tag  : string;  (* "p", "h1", "h2", "h3", "blockquote" *)
}

(** 解析 EPUB 文件，返回结构化数据

    EPUB 3 规范的核心解析流程：
    1. 解压 ZIP → 找到 META-INF/container.xml → 定位 content.opf
    2. 解析 content.opf → 提取元数据（书名、作者）和 spine（阅读顺序）
    3. 按 spine 顺序加载每个 XHTML 文件
    4. 提取纯文本段落

    TODO: 阶段二引入 camlzip + markup 库完成完整解析 *)
val parse : string (* file_path *) -> (epub_data, string) result
