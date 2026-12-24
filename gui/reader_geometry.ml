(** 阅读区坐标/选区几何辅助：窗口坐标到页面坐标、文本偏移、固定页偏移/链接命中、下划线点击、节流重绘。 *)

open Runtime_state
open Fixed_layout
open Annotation_model
open Fixed_page_render
open Status_navigation
open Bogue

type host = {
  h_chapter_of_page : int -> int;
  h_open_external_url : string -> bool;
  h_reset_selection : unit -> unit;
}

let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () = match !host_ref with Some h -> h | None -> failwith "reader geometry host not initialized"
let h_chapter_of_page a0 = (get_host ()).h_chapter_of_page a0
let h_open_external_url a0 = (get_host ()).h_open_external_url a0
let h_reset_selection () = (get_host ()).h_reset_selection ()

let line_at_y (page : Engine.page) (y : int) : Engine.line option =
  let rec loop y = function
    | [] -> None
    | [l] -> Some l
    | (l : Engine.line) :: rest ->
        if y < l.Engine.height then Some l
        else loop (y - l.Engine.height) rest
  in
  loop (max 0 y) page.Engine.lines
let line_top_at_y (page : Engine.page) (y : int)
    : (Engine.line * int) option =
  let y = max 0 y in
  let rec loop top = function
    | [] -> None
    | [l] -> Some (l, top)
    | (l : Engine.line) :: rest ->
        if y < top + l.Engine.height then Some (l, top)
        else loop (top + l.Engine.height) rest
  in
  loop 0 page.Engine.lines
(* 把窗口位置换算为固定页 (0-based 页索引, 归一化 x, y)，未旋转页面左上原点 *)
let fixed_page_point_at_window_pos (px : int) (py : int)
    : (int * float * float) option =
  if !fixed_spread_ref && !pdf_mode_ref then
    match !reader_room with
    | None -> None
    | Some room ->
        let lx = float px -. float (Layout.xpos room) in
        let ly = float py -. float (Layout.ypos room) in
        let hit = ref None in
        Array.iter (fun (g : spread_page_geom) ->
          if lx >= g.spg_x && lx <= g.spg_x +. g.spg_w
             && ly >= g.spg_y && ly <= g.spg_y +. g.spg_h then
            hit := Some g
        ) !fixed_spread_geom_ref;
        (match !hit with
         | None -> None
         | Some g ->
             let ru = (lx -. g.spg_x) /. max 1.0 g.spg_w in
             let rv = (ly -. g.spg_y) /. max 1.0 g.spg_h in
             let nx, ny =
               match ((!fixed_rotation_ref mod 360) + 360) mod 360 with
               | 90 -> (rv, 1.0 -. ru)
               | 180 -> (1.0 -. ru, 1.0 -. rv)
               | 270 -> (1.0 -. rv, ru)
               | _ -> (ru, rv)
             in
             Some (g.spg_index, nx, ny))
  else if !fixed_continuous_ref && !pdf_mode_ref then
    match !reader_room with
    | None -> None
    | Some room ->
        let lx = float px -. float (Layout.xpos room) in
        let ly = float py -. float (Layout.ypos room) in
        let geoms = !fixed_continuous_geom_ref in
        let scroll = !continuous_scroll_ref in
        let hit = ref None in
        (try
           Array.iteri (fun i (g : continuous_page_geom) ->
             let top = g.cg_top -. scroll in
             if lx >= g.cg_x && lx <= g.cg_x +. g.cg_w
                && ly >= top && ly <= top +. g.cg_h then begin
               hit := Some (i, g, top);
               raise Exit
             end
           ) geoms
         with Exit -> ());
        (match !hit with
         | None -> None
         | Some (i, g, top) ->
             let ru = (lx -. g.cg_x) /. max 1.0 g.cg_w in
             let rv = (ly -. top) /. max 1.0 g.cg_h in
             let nx, ny =
               match ((!fixed_rotation_ref mod 360) + 360) mod 360 with
               | 90 -> (rv, 1.0 -. ru)
               | 180 -> (1.0 -. ru, 1.0 -. rv)
               | 270 -> (1.0 -. rv, ru)
               | _ -> (ru, rv)
             in
             Some (i, nx, ny))
  else
  match !reader_room, !fixed_view_rect_ref with
  | Some room, Some r ->
      let lx = float px -. float (Layout.xpos room) -. r.Engine.fx_x in
      let ly = float py -. float (Layout.ypos room) -. r.Engine.fx_y in
      let ru = lx /. max 1.0 r.Engine.fx_w in
      let rv = ly /. max 1.0 r.Engine.fx_h in
      if ru < 0.0 || ru > 1.0 || rv < 0.0 || rv > 1.0 then None
      else
        let nx, ny =
          match ((r.Engine.fx_rotation mod 360) + 360) mod 360 with
          | 90 -> (rv, 1.0 -. ru)
          | 180 -> (1.0 -. ru, 1.0 -. rv)
          | 270 -> (1.0 -. rv, ru)
          | _ -> (ru, rv)
        in
        Some (!engine_cur_page, nx, ny)
  | _ -> None
let fixed_offset_at_window_pos (px : int) (py : int)
    : (int * int) option =
  match fixed_page_point_at_window_pos px py with
  | None -> None
  | Some (idx, nx, ny) ->
      (match !kernel_ref with
       | Some kernel ->
           (match Kernel.request kernel "Reader"
              (Printf.sprintf "get_fixed_char_offset:%d:%.6f:%.6f"
                 (idx + 1) nx ny) with
            | Some s ->
                (match int_of_string_opt s with
                 | Some off -> Some (idx, off)
                 | None -> None)
            | None -> None)
       | None -> None)
let fixed_link_at_window_pos (px : int) (py : int)
    : Book_format.fixed_link option =
  if not !fixed_mode_ref then None
  else
    match fixed_page_point_at_window_pos px py with
    | None -> None
    | Some (idx, nx, ny) ->
        let links = get_fixed_page_links_cached (idx + 1) in
        let tol = 0.002 in
        Array.find_opt (fun (l : Book_format.fixed_link) ->
          nx >= l.Book_format.fl_x0 -. tol
          && nx <= l.Book_format.fl_x1 +. tol
          && ny >= l.Book_format.fl_y0 -. tol
          && ny <= l.Book_format.fl_y1 +. tol
        ) links
let activate_fixed_link_at (px : int) (py : int) : bool =
  match fixed_link_at_window_pos px py with
  | None -> false
  | Some (l : Book_format.fixed_link) ->
      (match l.Book_format.fl_kind with
       | Book_format.Fl_goto target ->
           if target >= 0 && target < !fixed_page_count_ref then begin
             go_page_abs (target + 1);
             true
           end else false
       | Book_format.Fl_uri url ->
           h_open_external_url url)
let pos_to_anchor (ev : Tsdl.Sdl.event) : (int * int) option =
  if !fixed_mode_ref then
    let px, py = Mouse.pointer_pos ev in
    fixed_offset_at_window_pos px py
  else
  match !reader_room, !engine_font,
        List.nth_opt !engine_pages !engine_cur_page with
  | Some room, Some font, Some page ->
      let px, py = Mouse.pointer_pos ev in
      let lx = px - Layout.xpos room - !Menubar.margin_left_ref in
      let ly = py - Layout.ypos room in
      (match line_at_y page ly with
       | Some line ->
           let local = Engine.char_offset_at_x
               ~char_spacing:!Menubar.char_spacing_ref font line lx in
           let ch = h_chapter_of_page !engine_cur_page in
           Some (ch, line.Engine.start_off + local)
       | None -> None)
  | _ -> None
(* 根据章节内字符偏移查找所在下划线对应的笔记/高亮 *)
let target_at_offset (ch : int) (off : int)
    : [ `Note of int | `Highlight of int ] option =
  let note =
    let source_notes = if !fixed_mode_ref then !all_notes_ref else !page_notes in
    List.find_opt (fun (n : Db.note) ->
      n.Db.n_chapter_index = ch
      && n.Db.n_char_end_offset > n.Db.n_char_offset
      && off >= n.Db.n_char_offset
      && off < n.Db.n_char_end_offset) source_notes
  in
  match note with
  | Some n -> Some (`Note n.Db.n_id)
  | None ->
      let source_highlights =
        if !fixed_mode_ref then !all_highlights_ref else !page_highlights
      in
      List.find_opt (fun (h : Db.highlight) ->
        h.Db.h_chapter_index = ch
        && h.Db.h_end_offset > h.Db.h_start_offset
        && off >= h.Db.h_start_offset
        && off < h.Db.h_end_offset) source_highlights
      |> Option.map (fun h -> `Highlight h.Db.h_id)
let target_range = function
  | `Note id ->
      let source_notes = if !fixed_mode_ref then !all_notes_ref else !page_notes in
      Option.map (fun (n : Db.note) ->
          (n.Db.n_chapter_index, n.Db.n_char_offset, n.Db.n_char_end_offset))
        (List.find_opt (fun (n : Db.note) -> n.Db.n_id = id) source_notes)
  | `Highlight id ->
      let source_highlights =
        if !fixed_mode_ref then !all_highlights_ref else !page_highlights
      in
      Option.map (fun (h : Db.highlight) ->
          (h.Db.h_chapter_index, h.Db.h_start_offset, h.Db.h_end_offset))
        (List.find_opt (fun (h : Db.highlight) -> h.Db.h_id = id) source_highlights)
(* 点击位置落在带下划线的整段文字内（不限于最底部 8px），用于双击定位 *)
let underline_at_pos (px : int) (py : int)
    : [ `Note of int | `Highlight of int ] option =
  if !fixed_mode_ref then
    match fixed_offset_at_window_pos px py with
    | Some (ch, off) -> target_at_offset ch off
    | None -> None
  else
  match !reader_room, !engine_font,
        List.nth_opt !engine_pages !engine_cur_page with
  | Some room, Some font, Some page ->
      let lx = px - Layout.xpos room - !Menubar.margin_left_ref in
      let ly = py - Layout.ypos room in
      if lx < 0 then None
      else
        (match line_top_at_y page ly with
         | Some (line, _top) ->
             let line_w = Engine.display_width font
                 ~char_spacing:!Menubar.char_spacing_ref line.Engine.text in
             if lx > line_w + 2 then None
             else begin
               let local = Engine.char_offset_at_x
                   ~char_spacing:!Menubar.char_spacing_ref font line lx in
               let off = line.Engine.start_off + local in
               let ch = h_chapter_of_page !engine_cur_page in
               target_at_offset ch off
             end
         | _ -> None)
  | _ -> None
(* 点击下划线：单击把对应卡片置顶；快速双击再次闪烁高亮原文并将卡片置顶 *)
let handle_underline_click (target : [ `Note of int | `Highlight of int ])
    ~(force_double : bool) =
  let kind, id = match target with
    | `Note id -> (0, id)
    | `Highlight id -> (1, id)
  in
  let now = Unix.gettimeofday () in
  let is_double =
    force_double ||
    match !last_underline_click with
    | Some (k, i, t) when k = kind && i = id && now -. t < 0.5 -> true
    | _ -> false
  in
  last_underline_click := if is_double then None else Some (kind, id, now);
  let editing_new =
    match !new_note_editing_id, !editing_note_id with
    | Some a, Some b -> a = b
    | _ -> false
  in
  h_reset_selection ();
  !ensure_notes_visible_ref ();
  (match target_range target with
   | Some (ch, s, e) when ch >= 0 && e > s ->
       context_range_ref := Some (ch, s, e)
   | _ -> ());
  (match target with
   | `Note id ->
       focused_note_id := Some id;
       focused_highlight_id := None
   | `Highlight id ->
       focused_highlight_id := Some id;
       focused_note_id := None);
  (* 若刚取消了新建空白笔记（删除了红色下划线），需要整页重绘；否则只更新选区/闪烁层 *)
  if editing_new then render_underlines_only ();
  scroll_to_focused_ref := true;
  if is_double then begin
    (match target_range target with
     | Some (ch, s, e) when ch >= 0 && e > s -> flash_text_range ch s e
     | _ -> render_marks_only ());
    !refresh_notes_ref ()
  end else begin
    render_marks_only ();
    !refresh_notes_ref ()
  end
let throttle_render () =
  let now = Unix.gettimeofday () in
  if now -. !sel_last_render > 0.016 then begin
    sel_last_render := now;
    render_marks_only ()
  end
