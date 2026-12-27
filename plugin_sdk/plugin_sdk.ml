(** 原生 OCaml 插件 SDK 稳定门面（实现）。 *)

let api_version = 1
let abi_version = "labb-native-sdk-1"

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
  mi_section : string;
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
  si_key : string;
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

let empty_plugin ?(name = "Native Plugin") ?(version = "1.0.0")
    ?(description = "") () : plugin =
  {
    name;
    version;
    description;
    menu = [];
    toolbar = [];
    shortcuts = [];
    selection = [];
    left_sidebar = None;
    right_tabs = [];
    on_load = None;
    on_unload = None;
  }

let menu_item ~id ~label ?(section = "plugins") ?(order = 100)
    (action : action) : menu_item =
  { mi_id = id; mi_label = label; mi_section = section; mi_order = order;
    mi_action = action }

let toolbar_item ~id ~label ?(order = 100)
    ?(active = (fun _ -> false)) (action : action) : toolbar_item =
  { ti_id = id; ti_label = label; ti_order = order;
    ti_active = active; ti_action = action }

let shortcut_item ~id ~key ?(ctrl = false) ?(shift = false)
    (action : action) : shortcut_item =
  { si_id = id; si_key = key; si_ctrl = ctrl; si_shift = shift;
    si_action = action }

let selection_item ~id ~label ?(order = 200) (action : action) :
    selection_item =
  { seli_id = id; seli_label = label; seli_order = order;
    seli_action = action }

let panel ~id ~title (build : context -> int -> Bogue.Layout.t) : panel =
  { pn_id = id; pn_title = title; pn_build = build }

let register_hook : (plugin -> unit) ref = ref (fun _ -> ())

let register (p : plugin) : unit = !register_hook p
