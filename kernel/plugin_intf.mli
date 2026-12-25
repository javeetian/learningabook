(** 书籍句柄 —— 代表当前打开的书籍 *)
type book_handle = {
  id : string;
  title : string;
  author : string;
  file_path : string;
  total_pages : int;
}

(** 页码类型 *)
type page_number = int

(** 全局上下文，内核维护、插件只读 *)
type context = {
  (* 当前书籍状态 *)
  mutable current_book : book_handle option;
  mutable current_page : page_number;

  (* 用户选中文本 *)
  mutable selected_text : string option;
  mutable selection_range : (int * int) option;  (* 选中段落的起止字节偏移 *)

  (* 用户设置 *)
  mutable theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ];
  mutable font_size : int;
  mutable sidebar_visible : bool;

  (* 页面跳转请求（插件在 on_book_open 中设置，内核读取后跳转并清除） *)
  mutable target_page : int option;

  (* 事件总线引用（见 1.4） *)
  event_bus : Event_bus.t;
}

(** 插件标识信息（GUI / 内核 / 格式插件统一使用） *)
module type PLUGIN_INFO = sig
  val name : string
  val version : string
  val description : string
  (* 可选 i18n 键：None 时回退原始 name / description *)
  val name_key : string option
  val description_key : string option
end

(** 完整的插件签名 —— 每个插件模块必须满足 *)
module type PLUGIN = sig
  include PLUGIN_INFO

  (* ── 生命周期钩子 ── *)
  val on_load   : context -> unit
  val on_unload : unit -> unit
  val on_book_open   : book_handle -> unit
  val on_page_change : page_number -> unit
  val on_text_select : string -> int -> int -> unit
  val on_app_close   : unit -> unit  (* 退出时保存数据 *)

  (* ── UI 贡献点 ── *)
  val sidebar_widget  : context -> Bogue.Layout.t option
  val toolbar_buttons : unit -> (string * (unit -> unit)) list
  val menu_items      : unit -> (string * (unit -> unit)) list

  (* ── 数据导出（供其他插件通过内核查询） ── *)
  val handle_request  : string -> string option
    (** 接受请求字符串如 "get_highlights:page=42"，返回 JSON 或 None *)
end
