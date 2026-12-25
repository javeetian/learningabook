(** 右侧笔记/高亮/区域批注面板：卡片渲染、折叠/筛选、点击跳转、笔记编辑与保存。 *)

open Runtime_state
open Fixed_layout
open Ui_theme
open Ui_colors

type host = {
  h_cleanup_new_note : unit -> unit;
  h_close_selection_menu : unit -> unit;
  h_current_book_id : unit -> string;
  h_current_page_1 : unit -> int;
  h_current_highlight_rgb : unit -> int * int * int;
  h_delete_highlight_by_id : int -> unit;
  h_delete_note_by_id : int -> unit;
  h_do_full_layout : unit -> unit;
  h_flash_text_range : int -> int -> int -> unit;
  h_highlight_display_page : Db.highlight -> int;
  h_highlight_rgb : Db.highlight -> int * int * int;
  h_note_is_region : Db.note -> bool;
  h_note_region_rgb : Db.note -> int * int * int;
  h_page_of_anchor : int -> int -> int option;
  h_prev_utf8_boundary : string -> int -> int;
  h_refresh_page_notes : unit -> unit;
  h_refresh_statusbar : unit -> unit;
  h_refresh_toc : unit -> unit;
  h_render_cur : unit -> unit;
  h_render_marks_only : unit -> unit;
  h_render_underlines_only : unit -> unit;
  h_reset_selection : unit -> unit;
  h_selected_text : int -> int -> int -> string;
  h_selection_range : unit -> (int * int * int) option;
  h_go_page_abs : int -> unit;
  h_relayout : unit -> unit;
}

let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () = match !host_ref with Some h -> h | None -> failwith "notes panel host not initialized"
let h_cleanup_new_note () = (get_host ()).h_cleanup_new_note ()
let h_close_selection_menu () = (get_host ()).h_close_selection_menu ()
let h_current_book_id () = (get_host ()).h_current_book_id ()
let h_current_page_1 () = (get_host ()).h_current_page_1 ()
let h_current_highlight_rgb () = (get_host ()).h_current_highlight_rgb ()
let h_delete_highlight_by_id a0 = (get_host ()).h_delete_highlight_by_id a0
let h_delete_note_by_id a0 = (get_host ()).h_delete_note_by_id a0
let h_do_full_layout () = (get_host ()).h_do_full_layout ()
let h_flash_text_range a0 a1 a2 = (get_host ()).h_flash_text_range a0 a1 a2
let h_highlight_display_page a0 = (get_host ()).h_highlight_display_page a0
let h_highlight_rgb a0 = (get_host ()).h_highlight_rgb a0
let h_note_is_region a0 = (get_host ()).h_note_is_region a0
let h_note_region_rgb a0 = (get_host ()).h_note_region_rgb a0
let h_page_of_anchor a0 a1 = (get_host ()).h_page_of_anchor a0 a1
let h_prev_utf8_boundary a0 a1 = (get_host ()).h_prev_utf8_boundary a0 a1
let h_refresh_page_notes () = (get_host ()).h_refresh_page_notes ()
let h_refresh_statusbar () = (get_host ()).h_refresh_statusbar ()
let h_refresh_toc () = (get_host ()).h_refresh_toc ()
let h_render_cur () = (get_host ()).h_render_cur ()
let h_render_marks_only () = (get_host ()).h_render_marks_only ()
let h_render_underlines_only () = (get_host ()).h_render_underlines_only ()
let h_reset_selection () = (get_host ()).h_reset_selection ()
let h_selected_text a0 a1 a2 = (get_host ()).h_selected_text a0 a1 a2
let h_selection_range () = (get_host ()).h_selection_range ()
let h_go_page_abs x = (get_host ()).h_go_page_abs x
let h_relayout () = (get_host ()).h_relayout ()

(* ── 右侧笔记栏 ── *)

(** 笔记锚点对应的当前页（1-based）；旧数据回退到原 page 字段 *)
let note_display_page (note : Db.note) : int =
  if note.Db.n_chapter_index >= 0 then
    if !fixed_mode_ref then note.Db.n_chapter_index + 1
    else
      match h_page_of_anchor note.Db.n_chapter_index note.Db.n_char_offset with
      | Some p -> p + 1
      | None -> max 1 note.Db.n_page
  else max 1 note.Db.n_page

(** 把 "第 %d 页" 这类本地化格式串应用到页码；
    格式串损坏时退回简单的 "P<page>"。 *)
let note_page_label (page : int) =
  try
    Printf.sprintf
      (Scanf.format_from_string (Locale.tr "notes.page") "%d") page
  with _ -> Printf.sprintf "P%d" page

(** 悬停笔记内容时显示手型光标 *)
let hand_cursor = lazy (
  match Tsdl.Sdl.create_system_cursor Tsdl.Sdl.System_cursor.hand with
  | Ok c -> Some c
  | Error _ -> None)

include Ui_fallback_text

(** 把笔记正文转成带颜色的简单 HTML：Bogue 的 text_display 不支持文字颜色，
    用 html 控件的 <font color> 保证暗色主题下仍可读。 *)
let note_html ~(text_rgb : int * int * int) (text : string) =
  let (r, g, b) = text_rgb in
  let buf = Buffer.create (String.length text + 32) in
  String.iter (fun c ->
    match c with
    | '<' -> Buffer.add_string buf "&lt;"
    | '>' -> Buffer.add_string buf "&gt;"
    | '&' -> Buffer.add_string buf "&amp;"
    | '\n' -> Buffer.add_string buf "<br>"
    | c -> Buffer.add_char buf c
  ) text;
  Printf.sprintf {|<font color="#%02X%02X%02X">%s</font>|}
    r g b (Buffer.contents buf)

(** Bogue 的 html 控件未指定高度时默认使用 128px，导致卡片大面积留白；
    按 wrap_cjk 预先折好的行数计算实际文本高度，使笔记/高亮卡片贴合内容。 *)
let card_text_line_skip = lazy (
  try
    let f = Engine.open_font ~size:14 Engine.default_font_path in
    max 1 f.Engine.line_skip
  with _ -> 20)

let card_html_height ~(wrapped : string) : int =
  let lines =
    1 + String.fold_left (fun n c -> if c = '\n' then n + 1 else n) 0 wrapped
  in
  lines * Lazy.force card_text_line_skip + 2

(** 保存/取消编辑笔记（多行编辑器提供文本） *)
let save_note_text (note_id : int) (raw : string) =
  let text = String.trim raw in
  (try Tsdl.Sdl.stop_text_input () with _ -> ());
  if text <> "" then begin
    (match !db_ref with
     | Some db -> (try Db.update_note db note_id text with _ -> ())
     | None -> ());
    if !new_note_editing_id = Some note_id then new_note_editing_id := None;
    editing_note_id := None;
    Note_editor.clear_active_editor ();
    note_edit_draft := None;
    h_refresh_page_notes ();
    h_render_underlines_only ();
    !refresh_notes_ref ()
  end

let cancel_note_edit () =
  (try Tsdl.Sdl.stop_text_input () with _ -> ());
  h_cleanup_new_note ();
  editing_note_id := None;
  Note_editor.clear_active_editor ();
  note_edit_draft := None;
  new_note_editing_id := None;
  h_refresh_page_notes ();
  h_render_underlines_only ();
  !refresh_notes_ref ()

(** 同一页点击笔记/高亮卡片时：只在需要时清理选区/编辑状态，
    只刷新闪烁图层，不重绘整页、不重建笔记栏，避免闪烁和列表跳回顶部 *)
let prepare_same_page_card_click () =
  if !editing_note_id <> None then begin
    h_reset_selection ();
    h_render_underlines_only ();
    !refresh_notes_ref ()
  end else if h_selection_range () <> None then begin
    h_reset_selection ();
    h_render_marks_only ();
    !refresh_notes_ref ()
  end

(** 单击笔记：跳到所在页并短暂高亮对应原文；快速双击进入编辑 *)
let handle_note_click (note : Db.note) =
  let now = Unix.gettimeofday () in
  match !last_note_click with
  | Some (id, t) when id = note.Db.n_id && now -. t < 0.5 ->
      last_note_click := None;
      h_cleanup_new_note ();
      Hashtbl.remove collapsed_note_ids note.Db.n_id;
      editing_note_id := Some note.Db.n_id;
      new_note_editing_id := None;
      note_edit_draft := None;
      !refresh_notes_ref ()
  | _ ->
      last_note_click := Some (note.Db.n_id, now);
      let display_page = note_display_page note in
      if display_page = h_current_page_1 () then
        prepare_same_page_card_click ()
      else
        h_go_page_abs display_page;
      if note.Db.n_chapter_index >= 0
         && note.Db.n_char_end_offset > note.Db.n_char_offset then
        h_flash_text_range note.Db.n_chapter_index
          note.Db.n_char_offset note.Db.n_char_end_offset

(** 单击高亮卡片：跳到所在页并短暂高亮对应原文 *)
let handle_highlight_click (h : Db.highlight) =
  let display_page = h_highlight_display_page h in
  if display_page = h_current_page_1 () then
    prepare_same_page_card_click ()
  else
    h_go_page_abs display_page;
  if h.Db.h_chapter_index >= 0 && h.Db.h_end_offset > h.Db.h_start_offset then
    h_flash_text_range h.Db.h_chapter_index h.Db.h_start_offset h.Db.h_end_offset

(** 折叠/展开笔记或高亮卡片（只显示标题行） *)
let toggle_note_collapsed (note_id : int) =
  if Hashtbl.mem collapsed_note_ids note_id then
    Hashtbl.remove collapsed_note_ids note_id
  else
    Hashtbl.add collapsed_note_ids note_id ();
  !refresh_notes_ref ()

let toggle_highlight_collapsed (highlight_id : int) =
  if Hashtbl.mem collapsed_highlight_ids highlight_id then
    Hashtbl.remove collapsed_highlight_ids highlight_id
  else
    Hashtbl.add collapsed_highlight_ids highlight_id ();
  !refresh_notes_ref ()

(** 卡片标题：取内容前几个字符（折叠展开标题），去掉换行等空白 *)
let title_snippet ?(max_chars = 8) (text : string) : string =
  let buf = Buffer.create 32 in
  let n = String.length text in
  let count = ref 0 in
  let last_space = ref true in
  let i = ref 0 in
  let stop = ref false in
  while !i < n && not !stop do
    if !count >= max_chars then stop := true
    else begin
      let dec = String.get_utf_8_uchar text !i in
      let u = Uchar.utf_decode_uchar dec in
      let len = Uchar.utf_decode_length dec in
      let c = Uchar.to_int u in
      if c = 0x0A || c = 0x0D || c = 0x09 || c = 0x20 then begin
        if !count > 0 && not !last_space then begin
          Buffer.add_char buf ' ';
          incr count;
          last_space := true
        end
      end else begin
        Buffer.add_substring buf text !i len;
        incr count;
        last_space := false
      end;
      i := !i + len
    end
  done;
  let s = String.trim (Buffer.contents buf) in
  if !i < n && s <> "" then s ^ "…" else s

(** 卡片标题 = 内容前几个字 + 页码；正文为空时只显示页码 *)
let card_title (content : string) (page : int) : string =
  let snippet = title_snippet content in
  if snippet = "" then note_page_label page
  else snippet ^ " · " ^ note_page_label page

(** 笔记引用的原文：优先按选区/锚点从当前文本缓存取出，
    旧笔记锚点无效时回退到关联高亮的文本 *)
let note_quote_source_text (note : Db.note) : string =
  let raw =
    if note.Db.n_chapter_index >= 0
       && note.Db.n_char_end_offset > note.Db.n_char_offset then
      h_selected_text note.Db.n_chapter_index note.Db.n_char_offset
        note.Db.n_char_end_offset
    else ""
  in
  if raw <> "" then raw
  else
    match note.Db.n_highlight_id with
    | Some hid ->
        (match List.find_opt (fun (h : Db.highlight) -> h.Db.h_id = hid)
                 !all_highlights_ref with
         | Some h -> h.Db.h_text
         | None -> "")
    | None -> ""

(** 折叠引用文本中的换行/连续空白为单个空格，保持单行显示 *)
let normalize_quote_text (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let last_space = ref true in
  String.iter (fun c ->
    match c with
    | ' ' | '\n' | '\r' | '\t' ->
        if not !last_space then begin
          Buffer.add_char buf ' ';
          last_space := true
        end
    | _ ->
        Buffer.add_char buf c;
        last_space := false
  ) s;
  String.trim (Buffer.contents buf)

let card_quote_font = lazy (
  try Engine.open_font ~size:11 Engine.default_font_path
  with _ -> Engine.open_font ~size:14 Engine.default_font_path)

(** 引用小字单行显示：完整放得下时加中文引号，放不下时截断并加省略号 *)
let fit_quote_line (font : Engine.font) ~(max_w : int) (text : string) : string =
  if text = "" then ""
  else begin
    let open_q = "“" and close_q = "”" and ell = "…" in
    let width s = Engine.display_width font ~char_spacing:0 s in
    let ow = width open_q and cw = width close_q and ew = width ell in
    let max_inner = max_w - ow - cw in
    let full_w = width text in
    if max_w <= ew && max_w < full_w then ""
    else if full_w + ow + cw <= max_w then open_q ^ text ^ close_q
    else if max_inner <= ew then
      if ew <= max_w then ell else ""
    else
      let rec loop end_pos =
        let sub = String.sub text 0 end_pos in
        if width sub + ew <= max_inner then open_q ^ sub ^ ell ^ close_q
        else if end_pos = 0 then open_q ^ ell ^ close_q
        else loop (h_prev_utf8_boundary text end_pos)
      in
      loop (String.length text)
  end

(** 单条笔记卡片：折叠按钮 + 页码（点击跳转）+ 删除按钮 + 引用小字 + 自动换行的正文 *)
let build_note_card ~(width : int) ~(card_rgb : int * int * int)
    ~(text_rgb : int * int * int) ~(accent_rgb : int * int * int)
    ~(muted_rgb : int * int * int)
    (note : Db.note) : Bogue.Layout.t =
  let open Bogue in
  let display_page = note_display_page note in
  let accent = Draw.opaque accent_rgb in
  let title_text =
    if h_note_is_region note then begin
      let base =
        Locale.tr "notes.region_prefix" ^ " · " ^ note_page_label display_page
      in
      let snippet = title_snippet note.Db.n_content in
      if snippet = "" then base else snippet ^ " · " ^ base
    end else card_title note.Db.n_content display_page
  in
  let page_label =
    make_fallback_label ~size:11 ~fg:accent title_text in
  let page_btn = Widget.button ~kind:Button.Trigger
      ~label:(Widget.get_label page_label)
      ~bg_on:(Style.color_bg Draw.none)
      ~bg_off:(Style.color_bg Draw.none)
      ~bg_over:None
      ~action:(fun _ -> h_go_page_abs display_page) "" in
  let delete_label =
    Widget.label ~size:12 ~fg:(Draw.opaque (190, 90, 90)) "×" in
  let delete_btn = Widget.button ~kind:Button.Trigger
      ~label:(Widget.get_label delete_label)
      ~bg_on:(Style.color_bg Draw.none)
      ~bg_off:(Style.color_bg Draw.none)
      ~bg_over:None
      ~action:(fun _ -> h_delete_note_by_id note.Db.n_id) "" in
  let is_editing =
    match !editing_note_id with
    | Some id -> id = note.Db.n_id
    | None -> false
  in
  let collapsed =
    (not is_editing) && Hashtbl.mem collapsed_note_ids note.Db.n_id in
  let toggle_label =
    Widget.label ~size:14 ~fg:accent (if collapsed then "+" else "-") in
  let toggle_btn = Widget.button ~kind:Button.Trigger
      ~label:(Widget.get_label toggle_label)
      ~bg_on:(Style.color_bg Draw.none)
      ~bg_off:(Style.color_bg Draw.none)
      ~bg_over:None
      ~action:(fun _ ->
        if not is_editing then toggle_note_collapsed note.Db.n_id) "" in
  let header = Layout.flat ~sep:2 ~hmargin:2 ~vmargin:0 ~align:Draw.Center [
      Layout.resident toggle_btn;
      Layout.resident page_btn;
      Layout.resident delete_btn;
    ] in
  let content_w = max 80 (width - 22) in
  let quote_row =
    let raw = normalize_quote_text (note_quote_source_text note) in
    if raw = "" then []
    else
      let line =
        try fit_quote_line (Lazy.force card_quote_font)
              ~max_w:(max 20 (content_w - 8)) raw
        with _ -> raw
      in
      if line = "" then []
      else
        [ Layout.resident ~w:content_w
            (make_fallback_label ~size:11 ~align:Draw.Min
               ~fg:(Draw.opaque muted_rgb) line) ]
  in
  match !editing_note_id with
  | Some id when id = note.Db.n_id ->
      (* 双击进入编辑：卡片位置显示多行编辑器（回车换行）+ 保存/取消 *)
      let editor_bg =
        match current_theme_mode () with
        | `Dark -> (36, 36, 36)
        | `Paper -> (252, 247, 236)
        | `Ocean | `Forest | `Custom -> (Styles.get_theme (current_theme_mode ())).Styles.bg_color
        | `Light -> (255, 255, 255)
      in
      (* 编辑框背景独立于卡片高亮背景，文字颜色按编辑框背景取深/浅色，
         避免卡片背景为深色时白字落在浅色编辑框上看不见 *)
      let editor_fg = readable_text_rgb editor_bg in
      let initial_text, cursor_pos, scroll =
        match !note_edit_draft with
        | Some (id, txt, cur, scr) when id = note.Db.n_id -> (txt, cur, scr)
        | _ -> (note.Db.n_content, -1, 0)
      in
      let editor_font =
        let primary_path =
          try
            let p = reader_font_path () in
            if Sys.file_exists p then p else Engine.default_font_path
          with _ -> Engine.default_font_path
        in
        choose_engine_font_for_text ~size:14 ~primary_path initial_text
      in
      let editor =
        Note_editor.create ~width:(content_w - 2) ~initial:initial_text
          ~font:editor_font ~bg_rgb:editor_bg ~fg_rgb:editor_fg
          ~on_cancel:(fun () -> cancel_note_edit ())
          ~cursor_pos ~scroll
          ~on_change:(fun ed ->
            note_edit_draft :=
              Some (note.Db.n_id, Note_editor.get_text ed,
                    Note_editor.get_cursor ed, Note_editor.get_scroll ed))
          ~on_height_change:(fun _ ->
            Sync.push (fun () ->
              if !editing_note_id = Some note.Db.n_id then
                !refresh_notes_ref ()))
          () in
      let editor_room =
        match Note_editor.layout editor with
        | Some r -> r
        | None -> Layout.empty ~w:(content_w - 2) ~h:(Note_editor.height editor) ()
      in
      let editor_box =
        Layout.flat ~margins:1 ~background:(input_box_background ()) [editor_room] in
      let save () = save_note_text note.Db.n_id (Note_editor.get_text editor) in
      let save_btn = Widget.button ~kind:Button.Trigger
          (Locale.tr "notes.save") ~action:(fun _ -> save ()) in
      let cancel_btn = Widget.button ~kind:Button.Trigger
          (Locale.tr "notes.cancel") ~action:(fun _ -> cancel_note_edit ()) in
      Layout.tower ~sep:4 ~margins:3
        ~background:(Layout.opaque_bg card_rgb)
        (header :: (quote_row @ [
          editor_box;
          Layout.flat ~sep:6 ~hmargin:2 ~vmargin:0 ~align:Draw.Min [
            Layout.resident ~w:72 ~h:26 save_btn;
            Layout.resident ~w:72 ~h:26 cancel_btn;
          ];
        ]))
  | _ ->
      if collapsed then
        Layout.tower ~sep:2 ~margins:3
          ~background:(Layout.opaque_bg card_rgb) [header]
      else begin
        (* Bogue 的换行按空格切分，中文长句需要预先按显示宽度插入换行 *)
        let wrapped = wrap_cjk ~max_units:(max 16 (content_w / 8)) note.Db.n_content in
        let content =
          build_fallback_text_widget ~w:content_w
            ~h:(card_html_height ~wrapped) ~size:14
            ~line_h:(Lazy.force card_text_line_skip)
            ~fg:text_rgb ~bg:card_rgb wrapped in
        (* 单击显示对应段落；双击编辑笔记 *)
        Widget.add_connection content
          (Widget.connect_main content content
             (fun _ _ _ -> handle_note_click note)
             Trigger.buttons_down);
        (match Lazy.force hand_cursor with
         | Some c -> Widget.set_cursor content (Some c)
         | None -> ());
        Layout.tower ~sep:2 ~margins:3
          ~background:(Layout.opaque_bg card_rgb)
          (header :: (quote_row @ [
            Layout.resident ~w:content_w content;
          ]))
      end

(** 单条高亮卡片：页码（点击跳转）+ 删除按钮 + 高亮原文 *)
let build_highlight_card ~(width : int) ~(card_rgb : int * int * int)
    ~(text_rgb : int * int * int) ~(accent_rgb : int * int * int)
    (h : Db.highlight) : Bogue.Layout.t =
  let open Bogue in
  let display_page = h_highlight_display_page h in
  let accent = Draw.opaque accent_rgb in
  let page_label =
    make_fallback_label ~size:11 ~fg:accent
      (card_title h.Db.h_text display_page) in
  let page_btn = Widget.button ~kind:Button.Trigger
      ~label:(Widget.get_label page_label)
      ~bg_on:(Style.color_bg Draw.none)
      ~bg_off:(Style.color_bg Draw.none)
      ~bg_over:None
      ~action:(fun _ -> h_go_page_abs display_page) "" in
  let delete_label =
    Widget.label ~size:12 ~fg:(Draw.opaque (190, 90, 90)) "×" in
  let delete_btn = Widget.button ~kind:Button.Trigger
      ~label:(Widget.get_label delete_label)
      ~bg_on:(Style.color_bg Draw.none)
      ~bg_off:(Style.color_bg Draw.none)
      ~bg_over:None
      ~action:(fun _ -> h_delete_highlight_by_id h.Db.h_id) "" in
  let collapsed = Hashtbl.mem collapsed_highlight_ids h.Db.h_id in
  let toggle_label =
    Widget.label ~size:14 ~fg:accent (if collapsed then "+" else "-") in
  let toggle_btn = Widget.button ~kind:Button.Trigger
      ~label:(Widget.get_label toggle_label)
      ~bg_on:(Style.color_bg Draw.none)
      ~bg_off:(Style.color_bg Draw.none)
      ~bg_over:None
      ~action:(fun _ -> toggle_highlight_collapsed h.Db.h_id) "" in
  let hl_rgb = h_highlight_rgb h in
  let swatch_widget =
    Widget.box ~w:10 ~h:10
      ~style:(Style.of_bg (Style.opaque_bg hl_rgb)) ()
  in
  let swatch_room = Layout.resident ~w:12 ~h:12 swatch_widget in
  let header = Layout.flat ~sep:2 ~hmargin:2 ~vmargin:0 ~align:Draw.Center [
      Layout.resident toggle_btn;
      swatch_room;
      Layout.resident page_btn;
      Layout.resident delete_btn;
    ] in
  let content_w = max 80 (width - 22) in
  if collapsed then
    Layout.tower ~sep:2 ~margins:3
      ~background:(Layout.opaque_bg card_rgb) [header]
  else begin
    let wrapped = wrap_cjk ~max_units:(max 16 (content_w / 8)) h.Db.h_text in
    let content =
      build_fallback_text_widget ~w:content_w
        ~h:(card_html_height ~wrapped) ~size:14
        ~line_h:(Lazy.force card_text_line_skip)
        ~fg:text_rgb ~bg:card_rgb wrapped in
    Widget.add_connection content
      (Widget.connect_main content content
         (fun _ _ _ -> handle_highlight_click h)
         Trigger.buttons_down);
    (match Lazy.force hand_cursor with
     | Some c -> Widget.set_cursor content (Some c)
     | None -> ());
    Layout.tower ~sep:2 ~margins:3
      ~background:(Layout.opaque_bg card_rgb) [
        header;
        Layout.resident ~w:content_w content;
      ]
  end

(** 构建右侧笔记栏：标题/页码 + 可滚动笔记列表 + 添加输入框 *)
let build_notes_panel () : Bogue.Layout.t =
  let open Bogue in
  let theme_mode = current_theme_mode () in
  let theme = Styles.get_theme theme_mode in
  let is_dark = theme_mode = `Dark in
  let is_paper = theme_mode = `Paper in
  let is_derived =
    theme_mode = `Custom || theme_mode = `Ocean || theme_mode = `Forest
  in
  let (sr, sg, sb) = theme.Styles.sidebar_bg in
  let (tr, tg, tb) = theme.Styles.text_color in
  let accent_rgb = theme.Styles.accent_color in
  let text_rgb = (tr, tg, tb) in
  let muted_rgb =
    if is_dark then (160, 160, 160)
    else if is_paper then (120, 105, 85)
    else if is_derived then rgb_mix text_rgb theme.Styles.sidebar_bg 0.45
    else (120, 120, 120)
  in
  let line_rgb =
    if is_dark then (54, 54, 54)
    else if is_paper then (205, 192, 168)
    else if is_derived then rgb_mix text_rgb theme.Styles.sidebar_bg 0.2
    else (215, 215, 215)
  in
  let w = max 120 !notes_width_ref in
  let h = max 240 !notes_panel_height in
  let book_id = h_current_book_id () in
  let all_notes = !all_notes_ref in
  let all_highlights = !all_highlights_ref in
  let filter = !notes_filter_ref in
  let notes =
    List.filter (fun (n : Db.note) ->
      match filter with
      | Notes_filter_all -> true
      | Notes_filter_highlights -> false
      | Notes_filter_notes -> not (h_note_is_region n)
      | Notes_filter_regions -> h_note_is_region n
    ) all_notes
  in
  let highlights =
    match filter with
    | Notes_filter_all | Notes_filter_highlights -> all_highlights
    | Notes_filter_notes | Notes_filter_regions -> []
  in
  let sel = h_selection_range () in
  let title =
    Widget.label ~size:16 ~align:Draw.Min ~fg:(Draw.opaque text_rgb)
      (Locale.tr "notes.title") in
  let subtitle =
    if book_id = "" then
      Widget.label ~size:11 ~align:Draw.Min ~fg:(Draw.opaque muted_rgb)
        (Locale.tr "notes.no_book")
    else
      let count =
        try Printf.sprintf
              (Scanf.format_from_string (Locale.tr "notes.count") "%d")
              (List.length all_notes)
        with _ -> string_of_int (List.length all_notes)
      in
      let highlight_count =
        if all_highlights = [] then ""
        else
          try
            " · " ^ Printf.sprintf
              (Scanf.format_from_string (Locale.tr "highlight.count") "%d")
              (List.length all_highlights)
          with _ -> " · " ^ string_of_int (List.length all_highlights)
      in
      Widget.label ~size:11 ~align:Draw.Min ~fg:(Draw.opaque accent_rgb)
        (count ^ highlight_count)
  in
  let header = Layout.tower ~sep:1 ~hmargin:8 ~vmargin:6 ~align:Draw.Min [
      Layout.resident ~w:(w - 16) title;
      Layout.resident ~w:(w - 16) subtitle;
    ] in
  let separator =
    Layout.resident ~w ~h:1
      (Widget.box ~w ~h:1
         ~style:(Style.of_bg (Style.opaque_bg line_rgb)) ())
  in
  (* 筛选按钮：全部 / 高亮 / 普通笔记 / 区域批注 *)
  let panel_bg = (sr, sg, sb) in
  let active_bg = rgb_mix accent_rgb panel_bg 0.22 in
  let hover_bg = rgb_mix accent_rgb panel_bg 0.10 in
  let press_bg = rgb_mix accent_rgb panel_bg 0.30 in
  let make_filter_btn (f : notes_filter) (key : string) =
    let active = filter = f in
    let fg = if active then accent_rgb else muted_rgb in
    let bg = if active then active_bg else panel_bg in
    let lbl = Widget.label ~size:11 ~fg:(Draw.opaque fg) (Locale.tr key) in
    let btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label lbl)
        ~bg_on:(Style.opaque_bg press_bg)
        ~bg_off:(Style.opaque_bg bg)
        ~bg_over:(Some (Style.opaque_bg hover_bg))
        ~border_color:(Draw.opaque line_rgb)
        ~action:(fun _ ->
          if !notes_filter_ref <> f then begin
            notes_filter_ref := f;
            !refresh_notes_ref ()
          end)
        ""
    in
    Layout.resident ~name:("notes_filter_" ^ key) ~h:24 btn
  in
  let filter_row =
    Layout.flat ~name:"notes_filter_row" ~sep:4 ~hmargin:6 ~vmargin:2
      ~align:Draw.Min ~background:(Layout.opaque_bg panel_bg)
      [ make_filter_btn Notes_filter_all "notes.filter_all";
        make_filter_btn Notes_filter_highlights "notes.filter_highlights";
        make_filter_btn Notes_filter_notes "notes.filter_notes";
        make_filter_btn Notes_filter_regions "notes.filter_regions" ]
  in
  let card_w = max 90 (w - 12) in
  (* 笔记/高亮卡片背景使用对应高亮颜色，文字颜色按背景亮度自动取黑/白；
     focused 卡片在同色系上稍微加深/提亮以区分 *)
  let card_colors_for (base : int * int * int) (focused : bool) =
    let dark_bg = rgb_luminance base < 150.0 in
    let bg =
      if focused then
        if dark_bg then rgb_mix base (255, 255, 255) 0.84
        else rgb_mix base (0, 0, 0) 0.88
      else base
    in
    let txt = readable_text_rgb bg in
    let muted = rgb_mix txt bg 0.68 in
    let accent =
      if rgb_luminance bg < 150.0 then (225, 236, 255)
      else rgb_mix accent_rgb bg 0.85
    in
    (bg, txt, muted, accent)
  in
  let highlight_by_id (id : int) : Db.highlight option =
    List.find_opt (fun (h : Db.highlight) -> h.Db.h_id = id) highlights
  in
  let note_base_rgb (n : Db.note) : int * int * int =
    if h_note_is_region n then h_note_region_rgb n
    else begin
      let linked =
        match n.Db.n_highlight_id with
        | Some hid -> highlight_by_id hid
        | None ->
            if n.Db.n_char_end_offset > n.Db.n_char_offset then
              List.find_opt (fun (h : Db.highlight) ->
                h.Db.h_chapter_index = n.Db.n_chapter_index
                && h.Db.h_start_offset = n.Db.n_char_offset
                && h.Db.h_end_offset = n.Db.n_char_end_offset
              ) highlights
            else None
      in
      match linked with
      | Some h -> h_highlight_rgb h
      | None -> h_current_highlight_rgb ()
    end
  in
  let is_focused_note (n : Db.note) =
    !focused_note_id = Some n.Db.n_id in
  let is_focused_highlight (h : Db.highlight) =
    !focused_highlight_id = Some h.Db.h_id in
  (* 保持原顺序：高亮卡片在前、笔记卡片在后；focused 卡片仅改变底色，
     不再移到列表第一 *)
  let highlight_cards =
    List.map (fun (h : Db.highlight) ->
      let focused = is_focused_highlight h in
      let (bg, txt, _muted, accent) =
        card_colors_for (h_highlight_rgb h) focused
      in
      (build_highlight_card ~width:card_w ~card_rgb:bg ~text_rgb:txt
         ~accent_rgb:accent h,
       focused)) highlights in
  let note_cards =
    List.map (fun (n : Db.note) ->
      let focused = is_focused_note n in
      let (bg, txt, muted, accent) =
        card_colors_for (note_base_rgb n) focused
      in
      (build_note_card ~width:card_w ~card_rgb:bg ~text_rgb:txt
         ~accent_rgb:accent ~muted_rgb:muted n,
       focused)) notes in
  let tagged_cards = highlight_cards @ note_cards in
  let cards = List.map fst tagged_cards in
  (* 计算 focused 卡片在列表内容中的纵向范围，用于滚动定位 *)
  let focused_card_info =
    let y = ref 6 in
    let info = ref None in
    List.iter (fun (card, focused) ->
      let ch = Layout.height card in
      if focused then info := Some (!y, ch);
      y := !y + ch + 6) tagged_cards;
    !info
  in
  let list_content =
    if book_id = "" then
      Layout.resident
        (Widget.label ~size:12 ~fg:(Draw.opaque muted_rgb)
           (Locale.tr "notes.no_book"))
    else if cards = [] then
      Layout.resident
        (Widget.label ~size:12 ~fg:(Draw.opaque muted_rgb)
           (Locale.tr
              (if filter = Notes_filter_all then "notes.empty"
               else "notes.filter_empty")))
    else
      Layout.tower ~sep:6 ~margins:6 cards
  in
  let selection_row =
    match sel with
    | Some _ ->
        (* Bogue Label 按文字估算的宽度在高 DPI 下可能少 1 个字，这里给足
           整行宽度并左对齐，避免“已选中文字，点右键操作”末尾被裁剪 *)
        Layout.flat ~hmargin:8 ~vmargin:3 ~align:Draw.Min [
            Layout.resident ~w:(max 80 (w - 16)) ~h:18
              (Widget.label ~size:11 ~align:Draw.Min ~fg:(Draw.opaque accent_rgb)
                 (Locale.tr "selection.hint"));
          ]
    | None -> Layout.empty ~name:"selection_empty" ~w ~h:0 ()
  in
  let list_h =
    let used =
      Layout.height header + Layout.height separator
      + Layout.height filter_row + Layout.height selection_row + 2
    in
    max 60 (h - used)
  in
  let clip =
    Layout.make_clip ~w ~h:list_h ~scrollbar:true
      ~on_scroll:(fun vo -> notes_scroll_ref := vo)
      list_content
  in
  (* 重建笔记栏（编辑/保存/删除/主题切换等）时恢复滚动位置；
     点击下划线/新建笔记时滚动到对应卡片，但不改变它在列表中的顺序 *)
  (try
     match Layout.get_rooms clip with
     | _container :: bar :: _ ->
         let content_h = Layout.height list_content in
         let dh = max 0 (content_h - list_h) in
         let base_vo = max (-dh) (min 0 !notes_scroll_ref) in
         let vo =
           if !scroll_to_focused_ref then
             match focused_card_info with
             | Some (cy, ch) ->
                 let top = -base_vo in
                 let bottom = top + list_h in
                 if cy < top then -(max 0 (cy - 6))
                 else if cy + ch > bottom then
                   -(min dh (max 0 (cy + ch - list_h + 6)))
                 else base_vo
             | None -> base_vo
           else base_vo
         in
         let vo = max (-dh) (min 0 vo) in
         notes_scroll_ref := vo;
         if dh > 0 && vo <> 0 then begin
           let slider = Widget.get_slider (Layout.widget bar) in
           Slider.set slider (dh + vo)
         end
     | _ -> ()
   with _ -> ());
  scroll_to_focused_ref := false;
  Layout.tower ~name:"notes_panel" ~sep:0
    ~background:(Layout.opaque_bg (sr, sg, sb)) [
      header;
      separator;
      filter_row;
      selection_row;
      clip;
    ]

(** 重建并替换右侧笔记栏（页码变化、增删笔记、换书、换语言/主题时调用） *)
let refresh_notes_panel () =
  match !notes_room with
  | Some old_panel ->
      let enabled =
        try
          Gui_plugin_registry.is_enabled Gui_plugin_registry.default "NotesPanel"
        with _ -> true
      in
      let new_panel =
        if enabled then build_notes_panel ()
        else
          Bogue.Layout.empty ~w:(max 120 !notes_width_ref)
            ~h:(max 240 !notes_panel_height) ()
      in
      let _ = Bogue.Layout.replace_room ~by:new_panel old_panel in
      notes_room := Some new_panel;
      h_relayout ()
  | None -> ()

let () = refresh_notes_ref := refresh_notes_panel
