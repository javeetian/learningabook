(** 主题相关的界面配色：当前主题、深色判断、菜单/工具栏/分隔线/输入框颜色。 *)

open Ui_colors
open Runtime_state

let current_theme_mode () : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ] =
  match !kernel_ref with
  | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
  | None -> `Light

(** 当前是否为深色主题 *)
let is_dark_mode () = current_theme_mode () = `Dark
let is_paper_mode () = current_theme_mode () = `Paper

(** 当前主题是否属于深色底色（用于下划线、弹窗遮罩等细节） *)
let theme_uses_dark_colors () =
  match current_theme_mode () with
  | `Dark | `Ocean | `Forest -> true
  | `Custom ->
      let (r, g, b) = (Styles.get_theme `Custom).Styles.bg_color in
      rgb_is_dark (r, g, b)
  | _ -> false

(** 菜单/工具栏/目录等界面框架的背景色 *)
let chrome_bg_rgb () =
  match current_theme_mode () with
  | `Dark -> (20, 20, 20)
  | `Paper -> (238, 229, 207)
  | `Ocean | `Forest | `Custom ->
      (Styles.get_theme (current_theme_mode ())).Styles.sidebar_bg
  | `Light -> (Styles.get_theme `Light).Styles.sidebar_bg
let chrome_line_rgb () =
  match current_theme_mode () with
  | `Dark -> (54, 54, 54)
  | `Paper -> (177, 163, 137)
  | `Ocean | `Forest | `Custom ->
      let th = Styles.get_theme (current_theme_mode ()) in
      rgb_mix th.Styles.text_color th.Styles.sidebar_bg 0.25
  | `Light -> (196, 214, 236)

let titlebar_colors_for_theme () =
  let bg = chrome_bg_rgb () in
  let fg = (Styles.get_theme (current_theme_mode ())).Styles.text_color in
  (bg, fg)


let splitter_base_rgb () =
  match current_theme_mode () with
  | `Dark -> (58, 58, 58)
  | `Paper -> (214, 202, 177)
  | `Ocean | `Forest | `Custom ->
      let th = Styles.get_theme (current_theme_mode ()) in
      rgb_shift th.Styles.sidebar_bg
        (if rgb_is_dark th.Styles.sidebar_bg then 22 else -18)
  | `Light -> (212, 223, 237)
let splitter_hover_rgb () =
  match current_theme_mode () with
  | `Dark -> (88, 88, 88)
  | `Paper -> (194, 180, 153)
  | `Ocean | `Forest | `Custom ->
      let th = Styles.get_theme (current_theme_mode ()) in
      rgb_shift th.Styles.sidebar_bg
        (if rgb_is_dark th.Styles.sidebar_bg then 38 else -34)
  | `Light -> (190, 205, 224)

(** 输入框（带边框）的背景样式，跟随主题 *)
let input_box_background () =
  let (bg, bd) =
    match current_theme_mode () with
    | `Dark -> ((36, 36, 36), (105, 105, 105))
    | `Paper -> ((252, 247, 236), (170, 155, 128))
    | `Ocean | `Forest | `Custom ->
        let th = Styles.get_theme (current_theme_mode ()) in
        (th.Styles.bg_color, rgb_mix th.Styles.text_color th.Styles.sidebar_bg 0.42)
    | `Light -> ((255, 255, 255), (165, 165, 165))
  in
  Bogue.Layout.style_bg
    (Bogue.Style.create
       ~background:(Bogue.Style.Solid (Bogue.Draw.opaque bg))
       ~border:(Bogue.Style.mk_border
                  (Bogue.Style.mk_line ~color:(Bogue.Draw.opaque bd) ~width:1 ()))
       ())
