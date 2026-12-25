(** 书籍格式插件接口与活动格式注册表。

    每种书籍格式实现为一个静态插件（编译期链接进主程序），在 main.ml 中通过
    [Format_plugin.Make_text] / [Format_plugin.Make_fixed] 适配为内核插件后
    [Kernel.register] 统一注册（与其它插件共享元数据、启停、生命周期与持久化）：

      1. 新建一个库实现 [PARSER]（可重排文本）或 [FIXED_PARSER]（固定版式页面）；
      2. 在 main/dune 的 libraries 中加入该库；
      3. 在 main.ml 中以格式插件适配器注册到 Kernel。

    格式插件启用时由适配器调用 [register] / [register_fixed] 加入本活动注册表，
    禁用或卸载时调用 [unregister] 移除；文件选择框与 Reader 只看到当前启用的格式，
    通过本模块按扩展名选择对应格式解析器，无需修改 GUI 或 Reader 主流程。 *)

(** {2 可重排文本文档模型} *)

type paragraph = {
  p_text : string;
  p_tag : string;
}
(** 段落文本；p_tag 为 "p" / "h1" / "h2" 等。
    正文可用 "\001IMG:路径\002" 表示块级图片，
    "\001IMGI:路径\002" 表示随文字排列的行内图片。 *)

type chapter = {
  c_title : string;
  c_paragraphs : paragraph list;
  c_depth : int;       (* 目录层级：0 为顶级，1+ 为子章节 *)
  c_is_cover : bool;   (* 是否为独立封面章节 *)
}

type document = {
  title : string;
  author : string;
  chapters : chapter list;
  total_chars : int;
  cover_image : (string * string) option;  (* (扩展名如 ".jpg", 图片字节) *)
}

(** {2 固定版式（PDF / CBZ 等）文档模型}

    固定版式文档以“页”为最小单位，页面内容由格式插件按需渲染为位图。
    Reader/GUI 不关心底层是 PDF 引擎还是压缩包图片，只通过下面的
    [fixed_document] 读取页面元数据、书签目录并请求页面图像。 *)

type fixed_outline_entry = {
  fo_title : string;
  fo_page : int;       (* 0-based 页索引 *)
  fo_depth : int;      (* 目录层级，0 为顶级 *)
}

type fixed_page_info = {
  fp_index : int;      (* 0-based 页索引 *)
  fp_width : float;    (* 页面显示宽度，单位 pt（1/72 英寸） *)
  fp_height : float;   (* 页面显示高度，单位 pt *)
  fp_label : string;   (* 页面标签，如 "1" / "iv" / "封面" *)
  fp_text : string;    (* 可选文本层，扫描版可为空串 *)
}

type fixed_page_image = {
  fi_ext : string;     (* 图片扩展名，如 ".png" / ".jpg" *)
  fi_data : string;    (* 编码后的图片字节 *)
  fi_width : int;      (* 实际渲染像素宽度 *)
  fi_height : int;     (* 实际渲染像素高度 *)
}

type fixed_text_box = {
  ftb_start : int;     (* 字符在 fp_text 中的起始字节偏移 *)
  ftb_end : int;       (* 字符结束字节偏移（不含） *)
  ftb_x0 : float;      (* 归一化页面坐标 [0,1]，左上原点 *)
  ftb_y0 : float;
  ftb_x1 : float;
  ftb_y1 : float;
}

type fixed_text_layout = {
  ftl_width : float;   (* 页面宽度（pt） *)
  ftl_height : float;  (* 页面高度（pt） *)
  ftl_boxes : fixed_text_box array;
  (** 按文本顺序排列的字符框；空白/控制字符可为空框，由后端省略。
      坐标原点在页面左上角，便于 GUI 映射鼠标与绘制选区。 *)
}

type fixed_link_kind =
  | Fl_goto of int     (* 内部跳转：目标页索引（0-based） *)
  | Fl_uri of string   (* 外部链接：http/https/mailto 等 URI *)

type fixed_link = {
  fl_x0 : float;       (* 归一化页面坐标 [0,1]，未旋转页面左上原点 *)
  fl_y0 : float;
  fl_x1 : float;
  fl_y1 : float;
  fl_kind : fixed_link_kind;
}

type fixed_document = {
  fd_title : string;
  fd_author : string;
  fd_pages : fixed_page_info array;
  fd_outline : fixed_outline_entry list;
  fd_render_page :
    page:int -> max_width:int -> max_height:int ->
    (fixed_page_image, string) result;
  (** 渲染第 [page] 页（0-based）。[max_width] / [max_height] 为期望的
      像素包围盒，后端应保持页面宽高比并尽量适配该包围盒；返回图像实际
      像素尺寸。同一页可能以不同尺寸多次请求，结果应可重复调用。 *)
  fd_render_page_theme :
    (page:int -> max_width:int -> max_height:int ->
     theme_bg:int * int * int -> theme_fg:int * int * int ->
     (fixed_page_image, string) result) option;
  (** 可选的主题化渲染回调：按主题背景色 [theme_bg] 与前景色 [theme_fg]
      重新绘制页面（PDF 内容跟随界面主题）；[None] 表示该格式保持原图。 *)
  fd_close : unit -> unit;
  (** 关闭文档并释放后端资源；Reader 在换书/卸载时调用，必须幂等。 *)
  fd_page_layout :
    (page:int -> (fixed_text_layout, string) result) option;
  (** 可选的按页文本布局回调（用于固定页划词/高亮/笔记）；
      [None] 表示该格式暂不支持文本选区。 *)
  fd_page_links :
    (page:int -> (fixed_link list, string) result) option;
  (** 可选的按页链接回调（用于固定页链接跳转：内部跳页或外部 URI）；
      [None] 表示该格式不支持链接。 *)
  fd_page_text :
    (page:int -> (string, string) result) option;
  (** 可选的按页文本层惰性读取回调（用于大 PDF 打开时不一次性抽取全部文本）；
      [None] 表示文本已内联在 [fd_pages.(page).fp_text] 或该格式无文本层。 *)
}

(** {2 解析器接口} *)

(** 可重排文本格式解析器签名 —— 静态格式插件必须实现 *)
module type PARSER = sig
  val name : string
  val version : string
  val description : string
  (* 小写、带前导点的扩展名列表，例如 [".epub"] *)
  val extensions : string list
  val parse : string -> (document, string) result
end

(** 固定版式格式解析器签名 —— PDF / CBZ / CBR 等实现 *)
module type FIXED_PARSER = sig
  val name : string
  val version : string
  val description : string
  (* 小写、带前导点的扩展名列表，例如 [".pdf"] *)
  val extensions : string list
  (* 打开固定版式文件；可选 [password] 用于加密 PDF 等需要密码的格式。 *)
  val open_document :
    ?password:string -> string -> (fixed_document, string) result
  (* 快速探测文件能否打开（用于密码校验等场景），无需读取完整页面内容；
     需要密码或密码错误时返回包含 "PDF_PASSWORD_REQUIRED" 的错误信息。 *)
  val probe_open :
    ?password:string -> string -> (unit, string) result
end

type parsed_document =
  | Reflow_document of document
  | Fixed_document of fixed_document

(** {2 注册表} *)

val register : (module PARSER) -> unit
(** 注册可重排格式解析器；同名解析器后注册的会覆盖先注册的。
    通常由 [Format_plugin.Make_text] 适配器在插件 on_load 中调用。 *)

val register_fixed : (module FIXED_PARSER) -> unit
(** 注册固定版式格式解析器；同名解析器后注册的会覆盖先注册的。
    通常由 [Format_plugin.Make_fixed] 适配器在插件 on_load 中调用。 *)

val unregister : string -> unit
(** 按解析器名称注销活动解析器（插件禁用或卸载时调用）；不存在时忽略。 *)

type format_kind =
  | Text_format
  | Fixed_format

type format_info = {
  f_name : string;
  f_version : string;
  f_description : string;
  f_extensions : string list;
  f_kind : format_kind;
}

val list_formats : unit -> format_info list
(** 当前活动（已启用）格式插件信息，按注册顺序排列。 *)

val parsers : unit -> (module PARSER) list
(** 已注册的可重排解析器列表（按注册顺序）。 *)

val fixed_parsers : unit -> (module FIXED_PARSER) list
(** 已注册的固定版式解析器列表（按注册顺序）。 *)

val supported_extensions : unit -> string list
(** 所有已注册解析器（含固定版式）支持的扩展名（小写、去重，按注册顺序）。 *)

val looks_like_supported : string -> bool
(** 根据文件名/路径的扩展名判断是否支持。 *)

val find_for_path : string -> (module PARSER) option
(** 按路径扩展名选择可重排解析器。 *)

val parse_file : string -> (document, string) result
(** 按扩展名选择可重排解析器并解析文件；未知扩展名、固定版式格式或异常返回 [Error]。 *)

(** 按扩展名选择任意类型解析器并解析文件；Reader 使用此入口同时支持
    可重排与固定版式文档。未知扩展名或解析异常返回 [Error]。
    可选 [password] 传递给需要密码的固定版式解析器（如加密 PDF）。 *)
val parse_file_any : ?password:string -> string -> (parsed_document, string) result

(** 快速探测文件能否打开（不读取完整页面内容），用于打开前的密码校验；
    未知扩展名、需要密码或解析异常返回 [Error]。 *)
val probe_file_any : ?password:string -> string -> (unit, string) result
