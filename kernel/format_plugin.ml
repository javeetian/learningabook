(** 格式插件适配器：将 [Book_format.PARSER] / [Book_format.FIXED_PARSER]
    适配为内核插件，统一纳入元数据、启停、生命周期与持久化管理。

    插件启用（on_load）时把解析器注册到 [Book_format] 活动注册表；
    禁用或卸载（on_unload）时注销。这样禁用某个格式插件后，
    文件对话框过滤、[Book_format.parse_file_any] 与扩展名匹配都会自动排除该格式。 *)

open Plugin_intf

(** 格式插件在内核中的名称：解析器名转大写（epub -> EPUB） *)
let format_plugin_name (raw : string) : string = String.uppercase_ascii raw

(* 格式插件不参与书籍生命周期，也不贡献内核 UI *)
let _noop_book_open (_book : book_handle) = ()
let _noop_page_change (_page : page_number) = ()
let _noop_text_select (_text : string) (_start : int) (_end : int) = ()
let _noop_app_close () = ()
let _noop_sidebar (_ctx : context) : Bogue.Layout.t option = None
let _noop_toolbar () : (string * (unit -> unit)) list = []
let _noop_menu () : (string * (unit -> unit)) list = []

module Make_text (P : Book_format.PARSER) : Plugin_intf.PLUGIN = struct
  let name = format_plugin_name P.name
  let version = P.version
  let description = P.description
  let name_key = None
  let description_key = Some "plugin.format.text.desc"

  let on_load (_ctx : context) = Book_format.register (module P)
  let on_unload () = Book_format.unregister P.name

  let on_book_open = _noop_book_open
  let on_page_change = _noop_page_change
  let on_text_select = _noop_text_select
  let on_app_close = _noop_app_close

  let sidebar_widget = _noop_sidebar
  let toolbar_buttons = _noop_toolbar
  let menu_items = _noop_menu

  let handle_request (req : string) : string option =
    match req with
    | "extensions" -> Some (String.concat "," P.extensions)
    | "kind" -> Some "text"
    | _ -> None
end

module Make_fixed (F : Book_format.FIXED_PARSER) : Plugin_intf.PLUGIN = struct
  let name = format_plugin_name F.name
  let version = F.version
  let description = F.description
  let name_key = None
  let description_key = Some "plugin.format.fixed.desc"

  let on_load (_ctx : context) = Book_format.register_fixed (module F)
  let on_unload () = Book_format.unregister F.name

  let on_book_open = _noop_book_open
  let on_page_change = _noop_page_change
  let on_text_select = _noop_text_select
  let on_app_close = _noop_app_close

  let sidebar_widget = _noop_sidebar
  let toolbar_buttons = _noop_toolbar
  let menu_items = _noop_menu

  let handle_request (req : string) : string option =
    match req with
    | "extensions" -> Some (String.concat "," F.extensions)
    | "kind" -> Some "fixed"
    | _ -> None
end
