(** 主题定义 *)
type theme = {
  bg_color       : int * int * int;   (* RGB *)
  text_color     : int * int * int;
  accent_color   : int * int * int;
  sidebar_bg     : int * int * int;
  statusbar_bg   : int * int * int;
  highlight_colors : string list;
}

let light_theme = {
  bg_color       = (255, 255, 255);
  text_color     = (30, 30, 30);
  accent_color   = (70, 130, 180);
  (* 淡蓝顶栏/侧栏：与浅色主题的蓝色强调色呼应，避免默认灰色顶栏 *)
  sidebar_bg     = (226, 237, 250);
  statusbar_bg   = (222, 234, 248);
  highlight_colors = ["#FFFF00"; "#FFB6C1"; "#90EE90"; "#87CEEB"];
}

let dark_theme = {
  bg_color       = (16, 16, 16);
  text_color     = (232, 232, 232);
  accent_color   = (110, 170, 235);
  sidebar_bg     = (20, 20, 20);
  statusbar_bg   = (20, 20, 20);
  highlight_colors = ["#B8860B"; "#CD5C5C"; "#228B22"; "#4682B4"];
}

let paper_theme = {
  (* 纸色主题：略带泛黄的实体书纸张 + 深色墨迹文字 *)
  bg_color       = (245, 236, 214);
  text_color     = (48, 42, 34);
  accent_color   = (150, 104, 56);
  sidebar_bg     = (236, 225, 201);
  statusbar_bg   = (236, 225, 201);
  highlight_colors = ["#F0D98A"; "#E8B7A5"; "#C7D9A8"; "#B8D4E0"];
}

let ocean_theme = {
  (* 深海蓝：深蓝灰书页 + 浅蓝白文字 *)
  bg_color       = (30, 36, 48);
  text_color     = (224, 230, 240);
  accent_color   = (111, 168, 220);
  sidebar_bg     = (42, 50, 66);
  statusbar_bg   = (42, 50, 66);
  highlight_colors = ["#B8860B"; "#CD5C5C"; "#228B22"; "#4682B4"];
}

let forest_theme = {
  (* 森林绿：深绿书页 + 浅绿白文字 *)
  bg_color       = (30, 42, 32);
  text_color     = (226, 238, 221);
  accent_color   = (127, 185, 138);
  sidebar_bg     = (38, 51, 41);
  statusbar_bg   = (38, 51, 41);
  highlight_colors = ["#B8860B"; "#CD5C5C"; "#228B22"; "#4682B4"];
}

(* 自定义主题默认配色：柔和护眼绿，可在「主题 → 自定义...」中修改 *)
let default_custom_theme = {
  bg_color       = (226, 238, 221);
  text_color     = (38, 46, 34);
  accent_color   = (88, 130, 92);
  sidebar_bg     = (233, 241, 228);
  statusbar_bg   = (233, 241, 228);
  highlight_colors = ["#F0E68C"; "#E8B7A5"; "#C7D9A8"; "#B8D4E0"];
}

type custom_theme_entry = {
  ct_id : int;
  ct_name : string;
  ct_theme : theme;
}

let custom_themes_ref : custom_theme_entry list ref = ref []
let next_custom_id_ref = ref 1
let active_custom_id_ref : int option ref = ref None
let custom_theme_ref = ref default_custom_theme
let get_custom_theme () = !custom_theme_ref
let set_custom_theme (t : theme) = custom_theme_ref := t
let get_custom_themes () = !custom_themes_ref
let get_active_custom_id () = !active_custom_id_ref

let set_custom_themes (lst : custom_theme_entry list) =
  custom_themes_ref := lst;
  let max_id =
    List.fold_left (fun m e -> max m e.ct_id) 0 lst
  in
  next_custom_id_ref := max_id + 1;
  active_custom_id_ref := None

let find_custom_theme (id : int) =
  List.find_opt (fun e -> e.ct_id = id) !custom_themes_ref

let set_active_custom_theme (id : int) =
  match find_custom_theme id with
  | Some e ->
      active_custom_id_ref := Some id;
      custom_theme_ref := e.ct_theme
  | None -> ()

let clear_active_custom_theme () = active_custom_id_ref := None

let next_custom_id () =
  let id = !next_custom_id_ref in
  incr next_custom_id_ref;
  id

(** 新建或按名称更新自定义主题，并设为当前激活的自定义主题 *)
let upsert_custom_theme ~(name : string) (th : theme) : custom_theme_entry =
  let name = String.trim name in
  let norm = String.lowercase_ascii name in
  match List.find_opt
          (fun e -> String.lowercase_ascii (String.trim e.ct_name) = norm)
          !custom_themes_ref with
  | Some e ->
      let e' = { e with ct_name = name; ct_theme = th } in
      custom_themes_ref :=
        List.map (fun x -> if x.ct_id = e.ct_id then e' else x) !custom_themes_ref;
      active_custom_id_ref := Some e.ct_id;
      custom_theme_ref := th;
      e'
  | None ->
      let id = next_custom_id () in
      let e = { ct_id = id; ct_name = name; ct_theme = th } in
      custom_themes_ref := !custom_themes_ref @ [e];
      active_custom_id_ref := Some id;
      custom_theme_ref := th;
      e

let delete_custom_theme (id : int) : bool =
  let existed = List.exists (fun e -> e.ct_id = id) !custom_themes_ref in
  custom_themes_ref := List.filter (fun e -> e.ct_id <> id) !custom_themes_ref;
  if !active_custom_id_ref = Some id then active_custom_id_ref := None;
  existed

let get_theme (mode : [`Light | `Dark | `Paper | `Ocean | `Forest | `Custom]) : theme =
  match mode with
  | `Light -> light_theme
  | `Dark  -> dark_theme
  | `Paper -> paper_theme
  | `Ocean -> ocean_theme
  | `Forest -> forest_theme
  | `Custom -> !custom_theme_ref

(** 布局常量 *)
let default_leftbar_width  = 200
let default_rightbar_width = 250
let toolbar_height         = 40
let statusbar_height       = 30
let min_sidebar_width      = 150
let max_sidebar_width      = 400
