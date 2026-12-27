(** 原生 OCaml 插件 SDK 稳定门面：进程内 .cmxs 插件（manifest runtime = "ocaml-cmxs"）。
    插件链接本库，在模块顶层调用 [Plugin_sdk.register] 注册贡献与回调。
    宿主通过 Dynlink 加载 .cmxs 并通过 manifest 的 abi 字段校验兼容版本。

    注意：原生插件与宿主同进程运行，拥有完整权限，仅应安装受信任/已签名的插件。
    OCaml Dynlink 不支持卸载代码：禁用插件会注销贡献并调用 [on_unload]，
    重新启用会复用已加载模块；更新 .cmxs 文件后需要重启应用。 *)

val api_version : int
val abi_version : string

type context = {
  language : string;
  theme : string;
  book_title : string option;
  book_author : string option;
  page : int;
  total_pages : int;
  selection_text : string;
  fixed_layout : bool;
  refresh : unit -> unit;
  notify : string -> unit;
  show_modal : Bogue.Layout.t -> unit;
  close_modal : unit -> unit;
}

type action = context -> unit

type menu_item = {
  mi_id : string;
  mi_label : string;
  mi_section : string;   (* plugins / tools / file / view / settings / help *)
  mi_order : int;
  mi_action : action;
}

type toolbar_item = {
  ti_id : string;
  ti_label : string;
  ti_order : int;
  ti_active : context -> bool;
  ti_action : action;
}

type shortcut_item = {
  si_id : string;
  si_key : string;       (* SDL key name: F4 / K / space *)
  si_ctrl : bool;
  si_shift : bool;
  si_action : action;
}

type selection_item = {
  seli_id : string;
  seli_label : string;
  seli_order : int;
  seli_action : action;
}

type panel = {
  pn_id : string;
  pn_title : string;
  pn_build : context -> int -> Bogue.Layout.t;
}

type plugin = {
  name : string;
  version : string;
  description : string;
  menu : menu_item list;
  toolbar : toolbar_item list;
  shortcuts : shortcut_item list;
  selection : selection_item list;
  left_sidebar : panel option;
  right_tabs : panel list;
  on_load : (context -> unit) option;
  on_unload : (unit -> unit) option;
}

val empty_plugin :
  ?name:string -> ?version:string -> ?description:string -> unit -> plugin

val menu_item :
  id:string -> label:string -> ?section:string -> ?order:int ->
  (context -> unit) -> menu_item

val toolbar_item :
  id:string -> label:string -> ?order:int ->
  ?active:(context -> bool) -> (context -> unit) -> toolbar_item

val shortcut_item :
  id:string -> key:string -> ?ctrl:bool -> ?shift:bool ->
  (context -> unit) -> shortcut_item

val selection_item :
  id:string -> label:string -> ?order:int -> (context -> unit) -> selection_item

val panel :
  id:string -> title:string -> (context -> int -> Bogue.Layout.t) -> panel

(** 宿主的注册钩子；插件在顶层调用 [register] 即写入此钩子。 *)
val register_hook : (plugin -> unit) ref

val register : plugin -> unit
