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
  sidebar_bg     = (245, 245, 245);
  statusbar_bg   = (240, 240, 240);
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

let get_theme (mode : [`Light | `Dark | `Paper]) : theme =
  match mode with
  | `Light -> light_theme
  | `Dark  -> dark_theme
  | `Paper -> paper_theme

(** 布局常量 *)
let default_leftbar_width  = 200
let default_rightbar_width = 250
let toolbar_height         = 40
let statusbar_height       = 30
let min_sidebar_width      = 150
let max_sidebar_width      = 400
