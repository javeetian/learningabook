(** CBZ / CBR 图片页格式共用工具。 *)

type page_source = {
  ps_name : string;
  ps_load : unit -> (string, string) result;
}

val is_image_name : string -> bool
(** 按扩展名判断是否为支持的图片文件（jpg/png/gif/bmp/webp/tif/avif 等）。 *)

val image_ext_of_name : string -> string
(** 返回带前导点的规范化扩展名（小写），未知时返回 [".png"]。 *)

val normalize_sep : string -> string
val natural_compare : string -> string -> int
(** 按目录/文件名中的数字自然排序（page2 < page10）。 *)

val image_size : string -> int * int
(** 从图片字节解析像素宽高；无法识别时返回 [(0, 0)]。 *)

val read_file : string -> string
(** 读取整个二进制文件。 *)

val remove_tree : string -> unit
(** 递归删除目录或文件，忽略不存在的路径。 *)

val make_document :
  title:string ->
  author:string ->
  pages:page_source array ->
  close:(unit -> unit) ->
  Book_format.fixed_document
(** 将图片页列表包装成固定版式文档：按需加载页字节，页标签为 1-based
    序号，无文本层/文本选区布局（CBZ/CBR 暂不支持文本选择）。 *)
