(** 窗口界面辅助：外部链接、图标查找、自绘标题栏主题、软件亮度遮罩、菜单左对齐。 *)

open Runtime_state
open Ui_theme

(* Windows 标题栏深色模式与自绘标题栏（win_dark_title.c） *)
external set_dark_titlebar : bool -> bool = "caml_set_dark_titlebar"
external enable_custom_titlebar : int -> int -> bool = "caml_enable_custom_titlebar"
external titlebar_window_ready : unit -> bool = "caml_titlebar_window_ready"
(* 用系统默认浏览器/邮件客户端打开外部链接（Windows 使用 ShellExecuteW） *)
external open_url_system : string -> bool = "caml_open_url"
(* SDL2 拖放文件监听（sdl_drop_stub.c） *)
external init_drop_watch : unit -> bool = "caml_init_drop_watch"
external poll_drop_file : unit -> string = "caml_poll_drop_file"
(* 系统打印（win_print_stub.c）：1 成功，-1 取消，0 失败 *)
external print_bitmap_pages : int -> int -> (int -> string) -> string -> int = "caml_print_pages_with"

let open_path_with_system (path : string) : bool =
  if Sys.win32 then open_url_system path
  else
    let opener =
      if Sys.file_exists "/usr/bin/xdg-open" then "/usr/bin/xdg-open"
      else if Sys.file_exists "/usr/bin/open" then "/usr/bin/open"
      else "xdg-open"
    in
    (try
       ignore (Unix.create_process opener [|opener; path|]
                 Unix.stdin Unix.stdout Unix.stderr);
       true
     with _ -> false)

let open_external_url (raw : string) : bool =
  let url = String.trim raw in
  let lower = String.lowercase_ascii url in
  let starts p =
    String.length lower >= String.length p
    && String.sub lower 0 (String.length p) = p
  in
  let allowed =
    starts "http://" || starts "https://" || starts "mailto:"
    || starts "ftp://" || starts "ftps://"
  in
  let bad = ref false in
  String.iter (fun c ->
    let code = Char.code c in
    if code < 32 || code = 127 then bad := true
  ) url;
  if url = "" || !bad || not allowed then false
  else open_path_with_system url

(** 用系统文件管理器打开目录（不存在时返回 false） *)
let open_folder (path : string) : bool =
  let path = String.trim path in
  if path = "" || not (Sys.file_exists path) then false
  else
    let dir =
      if Sys.is_directory path then path else Filename.dirname path
    in
    open_path_with_system dir

(* Windows 统一使用应用内自绘标题栏（Win10/Win11 行为一致，跟随主题颜色） *)
let use_custom_titlebar () = Sys.win32

(** 查找 assets/icons/<name>：优先 exe 同目录，其次向上查找仓库根/当前目录 *)
let find_icon_path (name : string) : string option =
  let rec find_up (dir : string) =
    let candidate = Filename.concat dir (Filename.concat "assets/icons" name) in
    if Sys.file_exists candidate then Some candidate
    else
      let parent = Filename.dirname dir in
      if parent = dir || parent = "" then None else find_up parent
  in
  let exe_dir =
    try Filename.dirname Sys.executable_name with _ -> "." in
  let candidates =
    [Filename.concat exe_dir (Filename.concat "assets/icons" name);
     Filename.concat "assets/icons" name]
  in
  match find_up exe_dir with
  | Some p -> Some p
  | None -> List.find_opt Sys.file_exists candidates

let find_app_icon_path () : string option = find_icon_path "app.png"

(** 标题栏使用预缩放的小尺寸图标，缩小时“书”字仍然清晰可辨 *)
let find_titlebar_icon_path () : string option =
  match find_icon_path "app-titlebar.png" with
  | Some p -> Some p
  | None -> find_app_icon_path ()

(** 同步窗口标题栏颜色：设置 DWM 深色属性（窗口边框/阴影），
    并更新自绘标题栏的主题配色 *)
let apply_titlebar_theme () =
  ignore (set_dark_titlebar (theme_uses_dark_colors ()));
  match !titlebar_obj_ref with
  | Some tb ->
      let (bg, fg) = titlebar_colors_for_theme () in
      Title_bar.set_theme tb ~bg ~fg
  | None -> ()

(* 软件亮度遮罩：全屏半透明黑色层（不修改系统亮度，仅调暗本应用显示） *)
let brightness_screen_ref : Bogue.Layout.t option ref = ref None
let brightness_screen_widget_ref : Bogue.Widget.t option ref = ref None

let apply_brightness () =
  let v = max 0 (min 100 !Menubar.brightness_ref) in
  (* 100% -> 完全透明；0% -> alpha 210，仍保留少量可视度避免全黑无法操作 *)
  let alpha = int_of_float (float (100 - v) *. 2.1 +. 0.5) in
  match !brightness_screen_widget_ref with
  | None -> ()
  | Some w ->
      (try
         let box = Bogue.Widget.get_box w in
         Bogue.Box.set_style box
           (Bogue.Style.of_bg
              (Bogue.Style.Solid
                 (Bogue.Draw.set_alpha alpha Bogue.Draw.black)));
         Bogue.Widget.update w
       with _ -> ())

(** 把亮度遮罩所在图层移到所有图层（包括菜单栏/下拉菜单/弹窗图层）之上。
    每帧显示前调用；若已在最上层则不做任何改动。 *)
let ensure_brightness_on_top () =
  match !brightness_screen_ref with
  | None -> ()
  | Some screen ->
      if !Menubar.brightness_ref < 100 then
        (try
           let room : Bogue__B_layout.room = Obj.magic screen in
           let layer = room.Bogue__B_layout.layer in
           let is_top =
             match layer, Bogue__B_chain.last layer with
             | Some a, Some b -> a == b
             | _ -> false
           in
           if not is_top then begin
             let top = Bogue__B_chain.last layer in
             ignore (Bogue__B_chain.remove layer);
             let new_layer =
               Bogue__B_chain.insert_after top (Bogue__B_draw.new_layer ())
             in
             Bogue__B_layout.set_layer ~debug:false room new_layer
           end
         with _ -> ())

(** 把 Bogue 下拉菜单项文字改为左对齐（Bogue 默认在整行宽度内居中）。
    菜单项布局名称为 "menu entry label"，文字是其中的 Label 控件；
    这里直接将其 align 字段改为 Draw.Min。 *)
let left_align_menu_labels () =
  match !root_layout_ref with
  | None -> ()
  | Some root ->
      let rec visit (room : Bogue__B_layout.room) =
        (match room.Bogue__B_layout.name with
         | Some "menu entry label" ->
             Bogue__B_layout.iter_widgets (fun (w : Bogue__B_widget.t) ->
               match w.Bogue__B_widget.kind with
               | Bogue__B_widget.Label l ->
                   Obj.set_field (Obj.repr l) 1 (Obj.repr Bogue.Draw.Min)
               | _ -> ()) room
         | _ -> ());
        match room.Bogue__B_layout.content with
        | Bogue__B_layout.Rooms rooms -> List.iter visit rooms
        | Bogue__B_layout.Resident _ -> ()
      in
      (try visit (Obj.magic root : Bogue__B_layout.room) with _ -> ())

(** 根据当前界面语言选择覆盖对应文字系统的 UI 字体并应用到 Bogue 全局控件：
    中文使用默认 CJK 字体，日文/韩文使用系统 CJK 字体，
    其余语言优先使用 Arial Unicode MS（覆盖阿拉伯文、希伯来文、泰文、印地文等），
    避免切换多国语言后菜单/控件出现方框。 *)
let ui_font_path_for_language () : string =
  let lang = Locale.get_lang () in
  let candidates =
    match lang with
    | "zh-CN" | "zh-TW" ->
        [Engine.default_font_path;
         "C:/Windows/Fonts/msyh.ttc";
         "C:/Windows/Fonts/simsun.ttc"]
    | "ja" ->
        ["C:/Windows/Fonts/YuGothR.ttc";
         "C:/Windows/Fonts/msgothic.ttc";
         "C:/Windows/Fonts/msyh.ttc";
         Engine.default_font_path]
    | "ko" ->
        ["C:/Windows/Fonts/malgun.ttf";
         "C:/Windows/Fonts/ARIALUNI.ttf";
         Engine.default_font_path]
    | _ ->
        ["C:/Windows/Fonts/ARIALUNI.ttf";
         "C:/Windows/Fonts/segoeui.ttf";
         "C:/Windows/Fonts/Nirmala.ttf";
         "C:/Windows/Fonts/LeelawUI.ttf";
         "C:/Windows/Fonts/tahoma.ttf";
         "/System/Library/Fonts/Supplemental/Arial Unicode.ttf";
         "/usr/share/fonts/truetype/noto/NotoSansCJK-Regular.ttc";
         Engine.default_font_path]
  in
  match List.find_opt (fun p -> p <> "" && Sys.file_exists p) candidates with
  | Some p -> p
  | None -> Engine.default_font_path

let apply_ui_font_for_language () =
  let open Bogue in
  let path = ui_font_path_for_language () in
  (try Theme.set_label_font path with _ -> ());
  (try Theme.set_text_font path with _ -> ())
