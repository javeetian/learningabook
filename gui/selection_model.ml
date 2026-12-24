(** 阅读区选区模型：选区状态重置/范围/高亮与闪烁叠加、选中文本与鼠标键状态。 *)

open Runtime_state
open Annotation_model
open Page_anchor

(* ── 阅读区划词 ── *)

let reset_selection () =
  !cleanup_new_note_ref ();
  sel_anchor := None;
  sel_cursor := None;
  sel_dragging := false;
  context_range_ref := None;
  focused_note_id := None;
  focused_highlight_id := None;
  editing_note_id := None;
  Note_editor.clear_active_editor ();
  note_edit_draft := None;
  new_note_editing_id := None;
  flash_range := None;
  (match !flash_timeout with
   | Some t -> Bogue.Timeout.cancel t; flash_timeout := None
   | None -> ());
  !close_selection_menu_ref ();
  (match !kernel_ref with
   | Some k -> Kernel.clear_selection k
   | None -> ());
  Gui_plugin_registry.dispatch_selection Gui_plugin_registry.default "" None

(** 当前选区的 (章节, 起始偏移, 结束偏移)；没有有效选区时 None *)
let selection_range () : (int * int * int) option =
  match !sel_anchor, !sel_cursor with
  | Some (ch1, o1), Some (ch2, o2) when ch1 = ch2 ->
      let s = min o1 o2 and e = max o1 o2 in
      if e > s then Some (ch1, s, e) else None
  | _ -> None

(** 当前页需要绘制的选区范围（章节内字节偏移） *)
let selection_marks () : (int * int) list =
  match selection_range () with
  | Some (ch, s, e)
    when Array.length !ch_page_offset > 0
         && ch = chapter_of_page !engine_cur_page ->
      [(s, e)]
  | _ -> []

(** 当前页需要叠加绘制的高亮范围：选区 + 短暂闪烁；选区预览使用上次设置的高亮颜色 *)
let selection_flash_marks () : (int * int * (int * int * int)) list =
  let sel_rgb = current_highlight_rgb () in
  let selection =
    List.map (fun (s, e) -> (s, e, sel_rgb)) (selection_marks ())
  in
  let flash =
    match !flash_range with
    | Some (ch, s, e)
      when Array.length !ch_page_offset > 0
           && ch = chapter_of_page !engine_cur_page ->
        [(s, e, (255, 225, 90))]
    | _ -> []
  in
  selection @ flash

let selected_text (ch : int) (s : int) (e : int) : string =
  if ch < 0 || ch >= Array.length !ch_texts_cache then ""
  else begin
    let text = !ch_texts_cache.(ch) in
    let n = String.length text in
    let s = max 0 (min n s) and e = max 0 (min n e) in
    if e > s then String.trim (String.sub text s (e - s)) else ""
  end

let mouse_left_pressed () =
  let m, _ = Tsdl.Sdl.get_mouse_state () in
  Int32.logand m Tsdl.Sdl.Button.lmask = Tsdl.Sdl.Button.lmask

let current_page_source_range () : int * int =
  match List.nth_opt !engine_pages !engine_cur_page with
  | Some p -> Engine.page_source_range p
  | None -> (0, 0)
