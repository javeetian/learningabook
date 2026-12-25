(** 菜单栏 & 工具栏模块 *)

open Locale

(* ── 工具栏参数引用 ── *)

let margin_top_ref    : int ref = ref 10
let margin_bottom_ref : int ref = ref 10
let margin_left_ref   : int ref = ref 10
let margin_right_ref  : int ref = ref 10
let char_spacing_ref  : int ref = ref 0
let line_spacing_ref  : int ref = ref 0
let font_size_ref     : int ref = ref 18

(** 软件显示亮度（0–100，100 = 原始亮度）；由主窗口在后台用全屏半透明遮罩实现 *)
let brightness_ref : int ref = ref 100
let brightness_changed_cb : (int -> unit) ref = ref (fun _ -> ())
let brightness_label_ref : Bogue.Widget.t option ref = ref None

(** 任一排版参数变化后由主窗口设置，用于触发延迟重排 *)
let params_changed_cb : (unit -> unit) ref = ref (fun () -> ())

(** 按回车或输入框失焦时由主窗口设置，用于立即应用待处理的排版参数 *)
let params_commit_cb : (unit -> unit) ref = ref (fun () -> ())

(** ── PDF 阅读工具栏状态与回调（由主窗口注入） ── *)
let pdf_mode_get : (unit -> bool) ref = ref (fun () -> false)
let pdf_page_modes_get : (unit -> bool) ref = ref (fun () -> false)
let pdf_tool_get : (unit -> string) ref = ref (fun () -> "select")
let pdf_fit_get : (unit -> string) ref = ref (fun () -> "fit_page")
let pdf_continuous_get : (unit -> bool) ref = ref (fun () -> false)
let pdf_spread_get : (unit -> bool) ref = ref (fun () -> false)
let pdf_action_cb : (string -> unit) ref = ref (fun _ -> ())

(* ── 工具栏 ── *)

(** 工具栏输入框引用：窗口尺寸变化后 Bogue 可能重建纹理，需要重新绘制以保持可见 *)
let toolbar_inputs : Input_field.t list ref = ref []

(* 响应式工具栏：宽度足够时单行显示，否则两行显示 *)
let toolbar_single_row_ref = ref false
let toolbar_single_row_min_width_ref = ref 10000

let refresh_toolbar_inputs () =
  List.iter (fun (inp : Input_field.t) ->
    try Input_field.render inp with _ -> ()) !toolbar_inputs

(** 构建右侧工具栏，数值参数用输入框（只接受数字） *)
let build_top_toolbar ?(theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ] = `Light)
    ~(available_width : int)
    ?(plugin_buttons : (string * bool * (unit -> unit)) list = []) ()
    : Bogue.Layout.t =
  let open Bogue in
  toolbar_inputs := [];
  let (sep_rgb, input_bg, input_border) =
    match theme with
    | `Dark -> ((92, 92, 92), (36, 36, 36), (105, 105, 105))
    | `Paper -> ((175, 162, 137), (252, 247, 236), (170, 155, 128))
    | `Custom | `Ocean | `Forest ->
        let th = Styles.get_theme theme in
        let (sr, sg, sb) = th.Styles.sidebar_bg in
        let (tr, tg, tb) = th.Styles.text_color in
        let (br, bg, bb) = th.Styles.bg_color in
        let mix (r1, g1, b1) (r2, g2, b2) t =
          let clamp v = max 0 (min 255 v) in
          let f x y = clamp (int_of_float (float x *. t +. float y *. (1. -. t) +. 0.5)) in
          (f r1 r2, f g1 g2, f b1 b2)
        in
        let sep = mix (tr, tg, tb) (sr, sg, sb) 0.35 in
        let border = mix (tr, tg, tb) (sr, sg, sb) 0.42 in
        (sep, (br, bg, bb), border)
    | `Light -> ((160, 160, 160), (255, 255, 255), (165, 165, 165))
  in
  let (text_rgb, prompt_rgb) =
    match theme with
    | `Dark -> ((232, 232, 232), (140, 140, 140))
    | `Paper -> ((48, 42, 34), (125, 108, 86))
    | `Custom | `Ocean | `Forest ->
        let th = Styles.get_theme theme in
        let (tr, tg, tb) = th.Styles.text_color in
        let (sr, sg, sb) = th.Styles.sidebar_bg in
        let mix x y = max 0 (min 255 (int_of_float (float x *. 0.45 +. float y *. 0.55 +. 0.5))) in
        ((tr, tg, tb), (mix tr sr, mix tg sg, mix tb sb))
    | `Light -> ((30, 30, 30), (140, 140, 140))
  in
  let control_h = 28 in
  let input_w = 48 in
  (* Windows 风格的组间竖线（用 Label 绘制，窗口缩放后仍会重绘） *)
  let vsep () =
    Layout.resident ~name:"toolbar_sep" ~w:8 ~h:control_h
      (Widget.label ~size:16 ~fg:(Draw.opaque sep_rgb) "|")
  in
  (* 粗略估算标签宽度，英文标签（Bottom / Font size）比中文宽，避免被裁剪 *)
  (* 按 UTF-8 码点估算标签宽度（中文 16px、ASCII 9px），避免按字节计算导致
     每个中文字被算成 3 个字符，使窄窗口下工具栏控件被裁切 *)
  let label_width text =
    let w = ref 0 in
    String.iter (fun c ->
      let code = Char.code c in
      if code < 0x80 then w := !w + 9
      else if code land 0xC0 <> 0x80 then w := !w + 16
    ) text;
    max 28 (!w + 8)
  in
  let make_control label_text value_ref min_v max_v =
    let lbl = Widget.label ~size:14 label_text in
    let input =
      Input_field.create ~font_size:14 ~width:input_w ~height:control_h
        ~filter:Input_field.uint_filter ~max_chars:4
        ~bg_rgb:input_bg ~fg_rgb:text_rgb ~prompt_rgb ~border_rgb:input_border
        ~on_submit:(fun _ -> !params_commit_cb ())
        ~on_change:(fun inp ->
          (* 输入时实时写回引用；清空输入框按该项的最小值处理
             （边距/间距最小值为 0，字号最小值为 8），超出范围的其他输入忽略，
             值变化时通知主窗口延迟重排，避免输入多位数字中途重排卡住输入 *)
          let raw = String.trim (Input_field.get_text inp) in
          let parsed =
            if raw = "" then Some 0 else int_of_string_opt raw
          in
          match parsed with
          | Some v ->
              let v =
                if raw = "" then max min_v (min max_v v) else v
              in
              if v >= min_v && v <= max_v then begin
                let changed = !value_ref <> v in
                if changed then value_ref := v;
                if raw = "" then
                  (try Input_field.set_text inp (string_of_int v) with _ -> ());
                if changed then !params_changed_cb ()
              end
          | None -> ())
        (string_of_int !value_ref)
    in
    toolbar_inputs := input :: !toolbar_inputs;
    let input_room =
      match Input_field.layout input with
      | Some r -> r
      | None -> Layout.empty ~w:input_w ~h:control_h ()
    in
    let group = Layout.flat ~sep:4 ~hmargin:1 ~vmargin:0 ~align:Draw.Center
        [Layout.resident ~w:(label_width label_text) ~h:control_h lbl;
         input_room] in
    (* 控件组保持自然宽度，不随工具栏/窗口拉伸 *)
    Layout.disable_resize group;
    group
  in
  let make_brightness_control () =
    let label_text = Locale.tr "toolbar.brightness" in
    let lbl = Widget.label ~size:14 ~fg:(Draw.opaque text_rgb) label_text in
    let pct_text () = Printf.sprintf "%d%%" !brightness_ref in
    let pct_lbl = Widget.label ~size:13 ~fg:(Draw.opaque text_rgb) (pct_text ()) in
    brightness_label_ref := Some pct_lbl;
    let slider_len = 88 in
    let slider_h = 14 in
    let slider =
      Widget.slider_with_action ~step:1 ~kind:Slider.HBar
        ~value:!brightness_ref ~length:slider_len ~thickness:slider_h
        ~action:(fun v ->
          let v = max 0 (min 100 v) in
          brightness_ref := v;
          (try
             Widget.set_text pct_lbl (pct_text ());
             Widget.update pct_lbl
           with _ -> ());
          !brightness_changed_cb v)
        100
    in
    let slider_room = Layout.resident ~w:slider_len ~h:slider_h slider in
    let slider_wrap =
      Layout.tower ~name:"brightness_slider" ~sep:0 ~hmargin:0
        ~vmargin:((control_h - slider_h) / 2) [slider_room]
    in
    Layout.disable_resize slider_room;
    Layout.disable_resize slider_wrap;
    let label_room =
      Layout.resident ~w:(label_width label_text) ~h:control_h lbl
    in
    let pct_room = Layout.resident ~w:40 ~h:control_h pct_lbl in
    let group =
      Layout.flat ~sep:4 ~hmargin:1 ~vmargin:0 ~align:Draw.Center
        [label_room; slider_wrap; pct_room]
    in
    Layout.disable_resize label_room;
    Layout.disable_resize pct_room;
    Layout.disable_resize group;
    group
  in
  let margin_controls = [
    make_control (Locale.tr "toolbar.margin_top") margin_top_ref    0 100;
    make_control (Locale.tr "toolbar.margin_bottom") margin_bottom_ref 0 100;
    make_control (Locale.tr "toolbar.margin_left") margin_left_ref   0 100;
    make_control (Locale.tr "toolbar.margin_right") margin_right_ref  0 100;
  ] in
  let text_controls = [
    make_control (Locale.tr "toolbar.char_spacing") char_spacing_ref  0 20;
    make_control (Locale.tr "toolbar.line_spacing") line_spacing_ref  0 60;
    make_control (Locale.tr "toolbar.font_size") font_size_ref     8 72;
  ] in
  let brightness_control = make_brightness_control () in
  (* 控件组之间插入 1px 竖线 *)
  let rec with_seps = function
    | [] -> []
    | [c] -> [c]
    | c :: rest -> c :: vsep () :: with_seps rest
  in
  let make_bar controls =
    let bar = Layout.flat ~sep:6 ~hmargin:6 ~vmargin:3 ~align:Draw.Min
        (with_seps controls) in
    Layout.disable_resize bar;
    bar
  in
  (* 估算把所有控件放在同一行时所需宽度：控件自然宽度 + 竖线 + 间距 + 左右边距 *)
  let single_row_width controls =
    let layout_width l =
      try Layout.width l with _ -> 0
    in
    let n = List.length controls in
    let controls_w =
      List.fold_left (fun acc c -> acc + layout_width c) 0 controls
    in
    let seps_w = max 0 (n - 1) * 8 in
    let gaps_w = max 0 (2 * n - 2) * 6 in
    controls_w + seps_w + gaps_w + 12
  in
  let choose_rows controls ~split =
    let need_w = single_row_width controls in
    toolbar_single_row_min_width_ref := need_w;
    let single = available_width >= need_w in
    toolbar_single_row_ref := single;
    if single then [make_bar controls] else split ()
  in
  let plugin_controls =
    List.map (fun (label, active, action) ->
      let th = Styles.get_theme theme in
      let mix (r1, g1, b1) (r2, g2, b2) t =
        let clamp v = max 0 (min 255 v) in
        let f x y = clamp (int_of_float (float x *. t +. float y *. (1. -. t) +. 0.5)) in
        (f r1 r2, f g1 g2, f b1 b2)
      in
      let text_rgb = th.Styles.text_color in
      let accent = th.Styles.accent_color in
      let bg = th.Styles.bg_color in
      let border = mix text_rgb bg 0.32 in
      let off = if active then mix accent bg 0.32 else mix text_rgb bg 0.06 in
      let hover = if active then mix accent bg 0.45 else mix accent bg 0.18 in
      let press = mix accent bg 0.50 in
      let lbl =
        Label.create ~size:14 ~align:Draw.Center
          ~fg:(Draw.opaque text_rgb) label
      in
      let btn =
        Widget.button ~kind:Button.Trigger ~label:lbl
          ~bg_off:(Style.opaque_bg off)
          ~bg_on:(Style.opaque_bg press)
          ~bg_over:(Some (Style.opaque_bg hover))
          ~border_color:(Draw.opaque (if active then accent else border))
          ~action:(fun _ -> action ()) label
      in
      Layout.resident ~w:(max 44 (label_width label)) ~h:control_h btn
    ) plugin_buttons
  in
  if !pdf_mode_get () then begin
    (* PDF 固定版式模式：两行工具栏改为页面视图控制（与参数工具栏等高） *)
    let mix (r1, g1, b1) (r2, g2, b2) t =
      let clamp v = max 0 (min 255 v) in
      let f x y =
        clamp (int_of_float (float x *. t +. float y *. (1. -. t) +. 0.5))
      in
      (f r1 r2, f g1 g2, f b1 b2)
    in
    let accent_rgb = (Styles.get_theme theme).Styles.accent_color in
    let btn_bg = input_bg in
    let btn_hover = mix accent_rgb input_bg 0.16 in
    let btn_press = mix accent_rgb input_bg 0.30 in
    let btn_active = mix accent_rgb input_bg 0.42 in
    let make_tool_button label action active =
      let w = max 44 (label_width label) in
      let lbl =
        Label.create ~size:14 ~align:Draw.Center ~fg:(Draw.opaque text_rgb) label
      in
      let bg = if active then btn_active else btn_bg in
      let border = if active then accent_rgb else input_border in
      let over = if active then mix accent_rgb input_bg 0.52 else btn_hover in
      let btn =
        Widget.button ~kind:Button.Trigger ~label:lbl
          ~bg_off:(Style.opaque_bg bg)
          ~bg_on:(Style.opaque_bg btn_press)
          ~bg_over:(Some (Style.opaque_bg over))
          ~border_color:(Draw.opaque border)
          ~action:(fun _ -> !pdf_action_cb action)
          label
      in
      Layout.resident ~w ~h:control_h btn
    in
    let tool = !pdf_tool_get () in
    let fit = !pdf_fit_get () in
    let continuous = !pdf_continuous_get () in
    let spread = !pdf_spread_get () in
    let tool_buttons = [
      make_tool_button (Locale.tr "toolbar.pdf_select") "select" (tool = "select");
      make_tool_button (Locale.tr "toolbar.pdf_hand") "hand" (tool = "hand");
      make_tool_button (Locale.tr "toolbar.pdf_region") "region" (tool = "region");
      make_tool_button (Locale.tr "toolbar.pdf_ink") "ink" (tool = "ink");
      make_tool_button (Locale.tr "toolbar.pdf_arrow") "arrow" (tool = "arrow");
      make_tool_button (Locale.tr "toolbar.pdf_rect") "rect" (tool = "rect");
      make_tool_button (Locale.tr "toolbar.pdf_stamp") "stamp" (tool = "stamp");
      make_tool_button (Locale.tr "toolbar.pdf_zoom_in") "zoom_in" false;
      make_tool_button (Locale.tr "toolbar.pdf_zoom_out") "zoom_out" false;
      make_tool_button (Locale.tr "toolbar.pdf_rotate") "rotate" false;
    ] in
    let fit_buttons =
      [ make_tool_button (Locale.tr "toolbar.pdf_fit_page") "fit_page"
          (fit = "fit_page");
        make_tool_button (Locale.tr "toolbar.pdf_fit_width") "fit_width"
          (fit = "fit_width"); ]
      @ (if !pdf_page_modes_get () then
           [ make_tool_button (Locale.tr "toolbar.pdf_continuous") "toggle_continuous"
               continuous;
             make_tool_button (Locale.tr "toolbar.pdf_spread") "toggle_spread"
               spread; ]
         else [])
    in
    let all_controls =
      tool_buttons @ fit_buttons @ plugin_controls @ [brightness_control]
    in
    let pack_rows controls =
      let rec loop acc current rest =
        match rest with
        | [] ->
            List.rev
              (if current = [] then acc else make_bar (List.rev current) :: acc)
        | c :: tl ->
            let candidate = List.rev (c :: current) in
            if current = [] || single_row_width candidate <= available_width then
              loop acc (c :: current) tl
            else
              loop (make_bar (List.rev current) :: acc) [ c ] tl
      in
      loop [] [] controls
    in
    let rows =
      choose_rows all_controls ~split:(fun () -> pack_rows all_controls)
    in
    let bar = Layout.tower ~name:"top_toolbar" ~sep:0 ~margins:0 ~align:Draw.Min
        rows in
    Layout.disable_resize bar;
    bar
  end else begin
    (* 宽度足够时单行显示所有排版参数；窗口较窄时拆成两行以完整显示 *)
    let rest_controls = text_controls @ plugin_controls @ [brightness_control] in
    let rows =
      choose_rows (margin_controls @ rest_controls)
        ~split:(fun () ->
          [make_bar margin_controls; make_bar rest_controls])
    in
    let bar = Layout.tower ~name:"top_toolbar" ~sep:0 ~margins:0 ~align:Draw.Min
        rows in
    Layout.disable_resize bar;
    bar
  end

(* ── 菜单栏回调记录 ── *)

type menu_callbacks = {
  on_open_book_dialog : unit -> unit;
  on_open_book_new_tab : unit -> unit;
  on_open_book_new_window : unit -> unit;
  recent_files : unit -> (string * string) list;
  on_open_recent_file : string -> unit;
  on_import_notes : unit -> unit;
  on_export_notes : unit -> unit;
  on_export_notes_pdf : unit -> unit;
  on_export_page_image : unit -> unit;
  on_export_page_text : unit -> unit;
  on_print_pages : unit -> unit;
  on_print_notes : unit -> unit;
  on_show_doc_properties : unit -> unit;
  on_close : unit -> unit;
  on_switch_lang : Locale.lang -> unit;
  on_set_theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ] -> unit;
  current_theme : unit -> [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ];
  on_edit_custom_theme : unit -> unit;
  on_select_custom_theme : int -> unit;
  on_manage_custom_themes : unit -> unit;
  custom_theme_list : unit -> (int * string) list;
  active_custom_theme_id : unit -> int option;
  on_show_font_chooser : unit -> unit;
  on_show_translate_settings : unit -> unit;
  on_show_translate_history : unit -> unit;
  on_show_help : unit -> unit;
  on_show_about : unit -> unit;
  on_show_classroom_pending : unit -> unit;
  on_toggle_menubar : unit -> unit;
  on_toggle_fullscreen : unit -> unit;
  on_toggle_toc : unit -> unit;
  on_toggle_notes : unit -> unit;
  on_toggle_toolbar : unit -> unit;
  on_toggle_statusbar : unit -> unit;
  on_toggle_tabs : unit -> unit;
  is_tabs_visible : unit -> bool;
  on_toggle_zen : unit -> unit;
  is_zen : unit -> bool;
  on_show_search : unit -> unit;
  on_search_next : unit -> unit;
  on_search_prev : unit -> unit;
  on_close_search : unit -> unit;
  on_toggle_bookmark : unit -> unit;
  on_show_bookmarks : unit -> unit;
  is_bookmarked : unit -> bool;
  is_menubar_visible : unit -> bool;
  is_fullscreen : unit -> bool;
  is_toc_visible : unit -> bool;
  is_notes_visible : unit -> bool;
  is_toolbar_visible : unit -> bool;
  is_statusbar_visible : unit -> bool;
  load_setting : string -> string option;
  plugin_menu_items : Gui_plugin_intf.menu_section -> (string * (unit -> unit)) list;
  plugin_toolbar_items : unit -> (string * bool * (unit -> unit)) list;
  get_last_dir : unit -> string;
  get_home : unit -> string;
}

(* ── 菜单栏 ── *)

(** 构建菜单栏 *)
let build_menubar (callbacks : menu_callbacks) : Bogue.Layout.t =
  let open Bogue in
  let recent_entries : Menu.entry list =
    match callbacks.recent_files () with
    | [] ->
        [ { Menu.label = Menu.Text (Locale.tr "recent.empty");
            Menu.content = Menu.Action (fun () -> ()) } ]
    | items ->
        List.map (fun (path, label) ->
          { Menu.label = Menu.Text label;
            Menu.content = Menu.Action
                (fun () -> callbacks.on_open_recent_file path) }
        ) items
  in
  let file_menu : Menu.entry list = [
    { Menu.label = Menu.Text (Locale.tr "menu.open");
      Menu.content = Menu.Action (fun () -> callbacks.on_open_book_dialog ()) };
    { Menu.label = Menu.Text (Locale.tr "menu.open_new_window");
      Menu.content = Menu.Action (fun () -> callbacks.on_open_book_new_window ()) };
    { Menu.label = Menu.Text (Locale.tr "menu.recent_files");
      Menu.content = Menu.Tower recent_entries };
    { Menu.label = Menu.Text (Locale.tr "menu.import_notes");
      Menu.content = Menu.Action (fun () -> callbacks.on_import_notes ()) };
    { Menu.label = Menu.Text (Locale.tr "menu.export");
      Menu.content = Menu.Tower [
        { Menu.label = Menu.Text (Locale.tr "menu.export_notes");
          Menu.content = Menu.Action (fun () -> callbacks.on_export_notes ()) };
        { Menu.label = Menu.Text (Locale.tr "menu.export_notes_pdf");
          Menu.content = Menu.Action (fun () -> callbacks.on_export_notes_pdf ()) };
        { Menu.label = Menu.Text (Locale.tr "menu.export_page_image");
          Menu.content = Menu.Action (fun () -> callbacks.on_export_page_image ()) };
        { Menu.label = Menu.Text (Locale.tr "menu.export_page_text");
          Menu.content = Menu.Action (fun () -> callbacks.on_export_page_text ()) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.print_pages");
      Menu.content = Menu.Action (fun () -> callbacks.on_print_pages ()) };
    { Menu.label = Menu.Text (Locale.tr "menu.print_notes");
      Menu.content = Menu.Action (fun () -> callbacks.on_print_notes ()) };
    { Menu.label = Menu.Text (Locale.tr "menu.doc_properties");
      Menu.content = Menu.Action (fun () -> callbacks.on_show_doc_properties ()) };
    { Menu.label = Menu.Text (Locale.tr "menu.close");
      Menu.content = Menu.Action (fun () -> callbacks.on_close ()) };
  ] in
  let custom_theme_list = callbacks.custom_theme_list () in
  let custom_theme_entries =
    List.map (fun (id, name) ->
      { Menu.label = Menu.Text
            ((if callbacks.current_theme () = `Custom
                 && callbacks.active_custom_theme_id () = Some id
             then "● " else "○ ") ^ name);
        Menu.content = Menu.Action (fun () -> callbacks.on_select_custom_theme id) }
    ) custom_theme_list
  in
  let theme_entries : Menu.entry list =
    [ { Menu.label = Menu.Text
            ((if callbacks.current_theme () = `Light then "● " else "○ ")
             ^ Locale.tr "toolbar.light");
        Menu.content = Menu.Action (fun () -> callbacks.on_set_theme `Light) };
      { Menu.label = Menu.Text
            ((if callbacks.current_theme () = `Dark then "● " else "○ ")
             ^ Locale.tr "toolbar.dark");
        Menu.content = Menu.Action (fun () -> callbacks.on_set_theme `Dark) };
      { Menu.label = Menu.Text
            ((if callbacks.current_theme () = `Paper then "● " else "○ ")
             ^ Locale.tr "toolbar.paper");
        Menu.content = Menu.Action (fun () -> callbacks.on_set_theme `Paper) };
      { Menu.label = Menu.Text
            ((if callbacks.current_theme () = `Ocean then "● " else "○ ")
             ^ Locale.tr "theme.ocean");
        Menu.content = Menu.Action (fun () -> callbacks.on_set_theme `Ocean) };
      { Menu.label = Menu.Text
            ((if callbacks.current_theme () = `Forest then "● " else "○ ")
             ^ Locale.tr "theme.forest");
        Menu.content = Menu.Action (fun () -> callbacks.on_set_theme `Forest) };
    ]
    @ custom_theme_entries
    @ [ { Menu.label = Menu.Text
              ((if callbacks.current_theme () = `Custom
                   && callbacks.active_custom_theme_id () = None
                then "● " else "○ ")
               ^ Locale.tr "theme.custom");
          Menu.content = Menu.Action (fun () -> callbacks.on_edit_custom_theme ()) } ]
    @ (if custom_theme_list = [] then []
       else
         [ { Menu.label = Menu.Text (Locale.tr "theme.custom_manage");
             Menu.content =
               Menu.Action (fun () -> callbacks.on_manage_custom_themes ()) } ])
  in
  let entries : Menu.entry list = [
    { Menu.label = Menu.Text (Locale.tr "menu.file"); Menu.content = Menu.Tower file_menu };
    { Menu.label = Menu.Text (Locale.tr "menu.mode");
      Menu.content = Menu.Tower [
        { Menu.label = Menu.Text (Locale.tr "mode.reading");
          Menu.content = Menu.Action (fun () -> ()) };
        { Menu.label = Menu.Text (Locale.tr "mode.classroom");
          Menu.content = Menu.Action (fun () -> callbacks.on_show_classroom_pending ()) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.view");
      Menu.content = Menu.Tower [
        { Menu.label = Menu.Text
              ((if callbacks.is_tabs_visible () then "● " else "○ ")
               ^ Locale.tr "menu.view_tabs" ^ "  F5");
          Menu.content = Menu.Action (fun () -> callbacks.on_toggle_tabs ()) };
        { Menu.label = Menu.Text
              ((if callbacks.is_toolbar_visible () then "● " else "○ ")
               ^ Locale.tr "menu.view_toolbar" ^ "  F6");
          Menu.content = Menu.Action (fun () -> callbacks.on_toggle_toolbar ()) };
        { Menu.label = Menu.Text
              ((if callbacks.is_statusbar_visible () then "● " else "○ ")
               ^ Locale.tr "menu.view_statusbar" ^ "  F7");
          Menu.content = Menu.Action (fun () -> callbacks.on_toggle_statusbar ()) };
        { Menu.label = Menu.Text
              ((if callbacks.is_toc_visible () then "● " else "○ ")
               ^ Locale.tr "menu.view_toc" ^ "  F8");
          Menu.content = Menu.Action (fun () -> callbacks.on_toggle_toc ()) };
        { Menu.label = Menu.Text
              ((if callbacks.is_notes_visible () then "● " else "○ ")
               ^ Locale.tr "menu.view_notes" ^ "  F9");
          Menu.content = Menu.Action (fun () -> callbacks.on_toggle_notes ()) };
        { Menu.label = Menu.Text
              ((if callbacks.is_menubar_visible () then "● " else "○ ")
               ^ Locale.tr "menu.view_menubar" ^ "  F10");
          Menu.content = Menu.Action (fun () -> callbacks.on_toggle_menubar ()) };
        { Menu.label = Menu.Text
              ((if callbacks.is_fullscreen () then "● " else "○ ")
               ^ Locale.tr "menu.view_fullscreen" ^ "  F11");
          Menu.content = Menu.Action (fun () -> callbacks.on_toggle_fullscreen ()) };
        { Menu.label = Menu.Text
              ((if callbacks.is_zen () then "● " else "○ ")
               ^ Locale.tr "menu.view_zen" ^ "  F12");
          Menu.content = Menu.Action (fun () -> callbacks.on_toggle_zen ()) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.search_menu");
      Menu.content = Menu.Tower [
        { Menu.label = Menu.Text
              (Locale.tr "menu.search" ^ "  Ctrl+F");
          Menu.content = Menu.Action (fun () -> callbacks.on_show_search ()) };
        { Menu.label = Menu.Text
              (Locale.tr "menu.search_next" ^ "  F3");
          Menu.content = Menu.Action (fun () -> callbacks.on_search_next ()) };
        { Menu.label = Menu.Text
              (Locale.tr "menu.search_prev" ^ "  Shift+F3");
          Menu.content = Menu.Action (fun () -> callbacks.on_search_prev ()) };
        { Menu.label = Menu.Text
              (Locale.tr "menu.search_close" ^ "  Esc");
          Menu.content = Menu.Action (fun () -> callbacks.on_close_search ()) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.bookmarks");
      Menu.content = Menu.Tower [
        { Menu.label = Menu.Text
              ((if callbacks.is_bookmarked () then Locale.tr "menu.remove_bookmark"
                else Locale.tr "menu.add_bookmark") ^ "  Ctrl+D");
          Menu.content = Menu.Action (fun () -> callbacks.on_toggle_bookmark ()) };
        { Menu.label = Menu.Text (Locale.tr "menu.show_bookmarks");
          Menu.content = Menu.Action (fun () -> callbacks.on_show_bookmarks ()) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.theme");
      Menu.content = Menu.Tower theme_entries };
    { Menu.label = Menu.Text (Locale.tr "menu.settings");
      Menu.content = Menu.Tower [
        { Menu.label = Menu.Text (Locale.tr "menu.font");
          Menu.content = Menu.Action (fun () -> callbacks.on_show_font_chooser ()) };
        { Menu.label = Menu.Text (Locale.tr "menu.translate_settings");
          Menu.content = Menu.Action (fun () -> callbacks.on_show_translate_settings ()) };
        { Menu.label = Menu.Text (Locale.tr "menu.translate_history");
          Menu.content = Menu.Action (fun () -> callbacks.on_show_translate_history ()) };
        { Menu.label = Menu.Text (Locale.tr "menu.language");
          Menu.content = Menu.Tower [
            { Menu.label = Menu.Text "English";
              Menu.content = Menu.Action (fun () -> callbacks.on_switch_lang En) };
            { Menu.label = Menu.Text "中文";
              Menu.content = Menu.Action (fun () -> callbacks.on_switch_lang Zh) };
          ] };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.help");
      Menu.content = Menu.Tower [
        { Menu.label = Menu.Text (Locale.tr "menu.help_guide");
          Menu.content = Menu.Action (fun () -> callbacks.on_show_help ()) };
        { Menu.label = Menu.Text (Locale.tr "menu.about");
          Menu.content = Menu.Action (fun () -> callbacks.on_show_about ()) };
      ] };
  ] in
  let plugin_entries section =
    callbacks.plugin_menu_items section
    |> List.map (fun (label, action) ->
         { Menu.label = Menu.Text label;
           Menu.content = Menu.Action (fun () -> action ()) })
  in
  let append_plugins title_key section entries_list =
    match plugin_entries section with
    | [] -> entries_list
    | plugin_items ->
        List.map (fun (e : Menu.entry) ->
          if e.Menu.label = Menu.Text (Locale.tr title_key) then
            match e.Menu.content with
            | Menu.Tower sub ->
                { e with Menu.content = Menu.Tower (sub @ plugin_items) }
            | _ -> e
          else e
        ) entries_list
  in
  let entries =
    entries
    |> append_plugins "menu.file" Gui_plugin_intf.Menu_file
    |> append_plugins "menu.view" Gui_plugin_intf.Menu_view
    |> append_plugins "menu.settings" Gui_plugin_intf.Menu_settings
    |> append_plugins "menu.help" Gui_plugin_intf.Menu_help
  in
  let entries =
    match plugin_entries Gui_plugin_intf.Menu_tools with
    | [] -> entries
    | tools ->
        let tools_entry =
          { Menu.label = Menu.Text (Locale.tr "menu.tools");
            Menu.content = Menu.Tower tools }
        in
        let help_label = Menu.Text (Locale.tr "menu.help") in
        let rec insert_before_help = function
          | [] -> [tools_entry]
          | (e : Menu.entry) :: rest when e.Menu.label = help_label ->
              tools_entry :: e :: rest
          | e :: rest -> e :: insert_before_help rest
        in
        insert_before_help entries
  in
  let bar = Menu.bar entries in
  (* 菜单项保持文字的自然宽度并左对齐，窗口变宽时右侧留白；
     否则 Bogue 会把各菜单项按比例拉伸到整个窗口宽度 *)
  List.iter Layout.disable_resize (Layout.get_rooms bar);
  bar
