(** 书籍格式静态插件接口与注册表。

    每种书籍格式实现为一个静态插件（编译期链接进主程序），在 main.ml 中显式注册：

      1. 新建一个库实现 [PARSER]；
      2. 在 main/dune 的 libraries 中加入该库；
      3. 在 main.ml 中调用 [register (module Your_format)]。

    文件选择框与 Reader 会通过本模块按扩展名选择对应格式解析器，
    无需修改 GUI 或 Reader 主流程。 *)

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

(** 格式解析器签名 —— 静态格式插件必须实现 *)
module type PARSER = sig
  val name : string
  val version : string
  val description : string
  (* 小写、带前导点的扩展名列表，例如 [".epub"] *)
  val extensions : string list
  val parse : string -> (document, string) result
end

val register : (module PARSER) -> unit
(** 静态注册格式解析器；同名解析器后注册的会覆盖先注册的。 *)

val parsers : unit -> (module PARSER) list
(** 已注册的解析器列表（按注册顺序）。 *)

val supported_extensions : unit -> string list
(** 所有已注册解析器支持的扩展名（小写、去重，按注册顺序）。 *)

val looks_like_supported : string -> bool
(** 根据文件名/路径的扩展名判断是否支持。 *)

val find_for_path : string -> (module PARSER) option
(** 按路径扩展名选择解析器。 *)

val parse_file : string -> (document, string) result
(** 按扩展名选择解析器并解析文件；未知扩展名或解析异常返回 [Error]。 *)
