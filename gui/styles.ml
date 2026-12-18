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

let get_theme (mode : [`Light | `Dark]) : theme =
  match mode with
  | `Light -> light_theme
  | `Dark  -> dark_theme

(** 布局常量 *)
let default_leftbar_width  = 200
let default_rightbar_width = 250
let toolbar_height         = 40
let statusbar_height       = 30
let min_sidebar_width      = 150
let max_sidebar_width      = 400
