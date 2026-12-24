(** PDF 渲染后端抽象接口。

    PDF 解析层只依赖此接口，不直接依赖具体渲染库或外部工具：

    - 后端负责打开 PDF、读取页数/页面尺寸/元数据/书签目录，并按需把
      指定页渲染为图片字节；
    - 具体实现可以是 Poppler C API（poppler.dll / libpoppler）、MuPDF、
      PDFium，或调用外部 pdftoppm 等工具；
    - 新增后端只需实现 [S]，并在 Pdf_backend_selector 中选用，
      Reader/GUI 无需改动。

    所有页索引均为 0-based。 *)

module type S = sig
  (** 后端内部文档句柄 *)
  type doc

  val name : string
  (** 后端名称，用于日志，例如 "poppler-c" / "pdftoppm" *)

  val available : unit -> bool
  (** 当前运行环境是否可用（DLL/工具存在等） *)

  val open_document : ?password:string -> string -> (doc, string) result
  (** 打开 PDF 文件；加密 PDF 可传入 [password]。打开失败时返回 [Error]，
      需要密码或密码错误时返回包含 "PDF_PASSWORD_REQUIRED" 的错误信息。 *)

  val page_count : doc -> int
  (** 总页数（0 表示空文档）。 *)

  val page_info : doc -> int -> (Book_format.fixed_page_info, string) result
  (** 第 [page] 页（0-based）的页面尺寸（pt）、标签；文本层可留空并按需用
      {!page_text} 读取。 *)

  val page_text : doc -> int -> (string, string) result
  (** 惰性读取第 [page] 页（0-based）的文本层纯文本。 *)

  val outline : doc -> Book_format.fixed_outline_entry list
  (** 书签/目录；页码为 0-based，无法解析时返回 []。 *)

  val metadata : doc -> string * string
  (** 返回 (title, author)；缺失项返回空串。 *)

  val render_page :
    doc -> page:int -> max_width:int -> max_height:int ->
    (Book_format.fixed_page_image, string) result
  (** 渲染指定页（0-based）为图片字节；保持页面宽高比适配
      [max_width] × [max_height] 像素包围盒。 *)

  val render_page_theme :
    doc -> page:int -> max_width:int -> max_height:int ->
    theme_bg:int * int * int -> theme_fg:int * int * int ->
    (Book_format.fixed_page_image, string) result
  (** 按主题背景色与前景色渲染指定页（用于 PDF 内容跟随界面主题）；
      保持页面宽高比适配像素包围盒。 *)

  val page_layout :
    doc -> int -> (Book_format.fixed_text_layout, string) result
  (** 读取指定页（0-based）的字符框布局（归一化页面坐标），用于固定页
      划词/高亮/笔记；文本层为空时可返回空 boxes 的布局。 *)

  val page_links :
    doc -> int -> (Book_format.fixed_link list, string) result
  (** 读取指定页（0-based）的链接注释（内部跳页/外部 URI，归一化页面坐标）。 *)

  val close : doc -> unit
  (** 释放文档资源；可能被重复调用，需幂等。 *)
end
