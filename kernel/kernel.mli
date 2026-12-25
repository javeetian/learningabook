type t

val create     : unit -> t
val get_ctx    : t -> Plugin_intf.context
val register   : t -> (module Plugin_intf.PLUGIN) -> unit
val register_core : t -> (module Plugin_intf.PLUGIN) -> unit
val set_enabled : t -> string -> bool -> unit
val list_plugins : t -> (string * string * string * bool) list
val list_plugins_detailed : t -> (string * string * string * string option * string option * bool) list
val list_core_services : t -> (string * string * string) list
val is_core : t -> string -> bool
val is_enabled : t -> string -> bool
val load_enabled_states : t -> get_setting:(string -> string option) -> unit
val set_enabled_persistent : t -> save_setting:(string -> string -> unit) -> string -> bool -> unit

(* 生命周期入口 *)
val open_book      : t -> Plugin_intf.book_handle -> unit
val go_to_page     : t -> Plugin_intf.page_number -> unit
val select_text    : t -> string -> int -> int -> unit
val clear_selection : t -> unit
val set_theme      : t -> [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ] -> unit
val toggle_theme   : t -> unit
val shutdown       : t -> unit

(* UI 组装 *)
val collect_sidebar_widgets : t -> (string * Bogue.Layout.t) list
val collect_toolbar_buttons : t -> (string * (unit -> unit)) list
val collect_menu_items      : t -> (string * (unit -> unit)) list

(* 通信 *)
val request        : t -> string -> string -> string option
val publish_event  : t -> string -> string -> unit
