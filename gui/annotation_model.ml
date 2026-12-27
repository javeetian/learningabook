(** 批注模型：高亮颜色状态、高亮/笔记/区域/固定页链接查询、Engine 叠加层转换。 *)

open Runtime_state
open Fixed_layout
open Ui_colors
open Ui_theme

(* 固定版式链接缓存：页索引(1-based) -> 链接数组；换书时清空 *)
let fixed_links_cache : (int, Book_format.fixed_link array) Hashtbl.t =
  Hashtbl.create 16
let clear_fixed_links_cache () = Hashtbl.clear fixed_links_cache

(** 当前/上次设置的高亮颜色：通过右键色块、色盘或「...」单击修改后更新并写入设置，
    之后新建的高亮（「高亮」按钮、样式按钮或单击「...」）与拖动划词预览都使用该颜色 *)
let current_highlight_color_ref = ref default_highlight_color

let current_highlight_color () : string =
  match normalize_highlight_color !current_highlight_color_ref with
  | Some c -> c
  | None -> default_highlight_color

let current_highlight_rgb () : int * int * int =
  match parse_hex_color (current_highlight_color ()) with
  | Some rgb -> rgb
  | None -> (255, 224, 102)

let remember_highlight_color (color : string) : string =
  let norm =
    match normalize_highlight_color color with
    | Some c -> c
    | None -> default_highlight_color
  in
  current_highlight_color_ref := norm;
  (match !db_ref with
   | Some db -> (try Db.save_setting db "highlight_color" norm with _ -> ())
   | None -> ());
  norm

(** 自定义颜色单独记住：只由色盘弹窗中的「自定义颜色」输入框应用更新并写入
    `custom_highlight_color`，右键预设色块和色盘网格色块都不会覆盖它 *)
let custom_highlight_color_ref : string option ref = ref None

let remember_custom_highlight_color (color : string) : string =
  let norm =
    match normalize_highlight_color color with
    | Some c -> c
    | None -> default_highlight_color
  in
  custom_highlight_color_ref := Some norm;
  (match !db_ref with
   | Some db -> (try Db.save_setting db "custom_highlight_color" norm with _ -> ())
   | None -> ());
  norm

let custom_highlight_color () : string =
  match !custom_highlight_color_ref with
  | Some c ->
      (match normalize_highlight_color c with
       | Some norm -> norm
       | None -> default_highlight_color)
  | None -> default_highlight_color

let custom_highlight_rgb () : int * int * int =
  match parse_hex_color (custom_highlight_color ()) with
  | Some rgb -> rgb
  | None -> (255, 224, 102)

(** 当前页需要画点下划线的笔记范围（只包含从选区创建的笔记） *)
let note_underline_ranges () : (int * int) list =
  List.filter_map (fun (n : Db.note) ->
    if n.Db.n_chapter_index >= 0
       && n.Db.n_char_end_offset > n.Db.n_char_offset
    then Some (n.Db.n_char_offset, n.Db.n_char_end_offset)
    else None) !page_notes

(* 高亮颜色调色板（背景高亮/下划线/删除线共用）与样式辅助 *)

let highlight_rgb (h : Db.highlight) : int * int * int =
  match parse_hex_color h.Db.h_color with
  | Some rgb -> rgb
  | None -> (255, 224, 102)

let highlight_style_code (h : Db.highlight) : string =
  match h.Db.h_style with
  | "underline" -> "underline"
  | "strikethrough" -> "strikethrough"
  | _ -> "highlight"

let highlight_engine_style (h : Db.highlight) : Engine.text_annotation_style =
  match highlight_style_code h with
  | "underline" -> Engine.Mark_underline
  | "strikethrough" -> Engine.Mark_strikethrough
  | _ -> Engine.Mark_highlight

let highlight_fixed_overlay_style (h : Db.highlight)
    : Engine.fixed_overlay_style * int =
  match highlight_style_code h with
  | "underline" -> (Engine.Fo_underline, 235)
  | "strikethrough" -> (Engine.Fo_strikethrough, 235)
  | _ -> (Engine.Fo_fill, 95)

(** 区域批注笔记：归一化矩形有效且非空 *)
let note_is_region (n : Db.note) : bool =
  n.Db.n_region_x0 >= 0.0 && n.Db.n_region_y0 >= 0.0
  && n.Db.n_region_x1 > n.Db.n_region_x0
  && n.Db.n_region_y1 > n.Db.n_region_y0

let note_region_rgb (n : Db.note) : int * int * int =
  match parse_hex_color n.Db.n_region_color with
  | Some rgb -> rgb
  | None -> current_highlight_rgb ()

let region_overlay_for_note (n : Db.note) : Engine.fixed_overlay option =
  if note_is_region n then
    let (r, g, b) = note_region_rgb n in
    Some { Engine.fo_x0 = n.Db.n_region_x0; fo_y0 = n.Db.n_region_y0;
           fo_x1 = n.Db.n_region_x1; fo_y1 = n.Db.n_region_y1;
           fo_color = (r, g, b, 225); fo_style = Engine.Fo_region }
  else None

let region_draft_overlay_for_page (page_idx : int) : Engine.fixed_overlay option =
  match !region_draft_ref with
  | Some (p, x0, y0, x1, y1, (r, g, b)) when p = page_idx ->
      Some { Engine.fo_x0 = min x0 x1; fo_y0 = min y0 y1;
             fo_x1 = max x0 x1; fo_y1 = max y0 y1;
             fo_color = (r, g, b, 235); fo_style = Engine.Fo_region }
  | _ -> None

(** 框选工具激活时在已有区域四角绘制小方块，提示可拖动/缩放 *)
let region_handles_for_note (n : Db.note) : Engine.fixed_overlay list =
  if note_is_region n && !fixed_tool_ref = `Region
     && !region_drag_note_id_ref <> Some n.Db.n_id then
    let (r, g, b) = note_region_rgb n in
    let hs = 0.009 in
    let x0 = n.Db.n_region_x0 and y0 = n.Db.n_region_y0 in
    let x1 = n.Db.n_region_x1 and y1 = n.Db.n_region_y1 in
    List.map (fun (cx, cy) ->
        { Engine.fo_x0 = cx -. hs; fo_y0 = cy -. hs;
          fo_x1 = cx +. hs; fo_y1 = cy +. hs;
          fo_color = (r, g, b, 235); fo_style = Engine.Fo_fill })
      [ (x0, y0); (x1, y0); (x0, y1); (x1, y1) ]
  else []

(** 区域的叠加层：拖拽已有区域时隐藏原位置，避免与草稿重叠；
    框选工具下额外返回四角缩放手柄 *)
let region_overlays_for_note (n : Db.note) : Engine.fixed_overlay list =
  if !region_drag_note_id_ref = Some n.Db.n_id then []
  else
    match region_overlay_for_note n with
    | Some o -> o :: region_handles_for_note n
    | None -> []

(** 命中测试已有区域：靠近边/角返回缩放模式（-1 左/上，1 右/下），
    内部返回移动模式；用于框选工具拖动已有矩形移动或缩放 *)
let region_hit_test (page_idx : int) (nx : float) (ny : float)
    : (Db.note * region_drag_mode) option =
  List.find_map (fun (n : Db.note) ->
      if not (note_is_region n) || n.Db.n_chapter_index <> page_idx then None
      else
        let x0 = n.Db.n_region_x0 and y0 = n.Db.n_region_y0 in
        let x1 = n.Db.n_region_x1 and y1 = n.Db.n_region_y1 in
        let tx = min 0.014 (max 0.004 ((x1 -. x0) *. 0.25)) in
        let ty = min 0.014 (max 0.004 ((y1 -. y0) *. 0.25)) in
        if nx < x0 -. tx || nx > x1 +. tx
           || ny < y0 -. ty || ny > y1 +. ty then None
        else begin
          let dl = Float.abs (nx -. x0) and dr = Float.abs (nx -. x1) in
          let dt = Float.abs (ny -. y0) and db = Float.abs (ny -. y1) in
          let hx = if min dl dr <= tx then (if dl <= dr then -1 else 1) else 0 in
          let hy = if min dt db <= ty then (if dt <= db then -1 else 1) else 0 in
          if hx <> 0 || hy <> 0 then
            Some (n, Region_drag_resize (hx, hy))
          else if nx >= x0 && nx <= x1 && ny >= y0 && ny <= y1 then
            Some (n, Region_drag_move)
          else None
        end
    ) !all_notes_ref


let fixed_drawing_tool () =
  match !fixed_tool_ref with
  | `Ink -> Some `Ink
  | `Arrow -> Some `Arrow
  | `Rect -> Some `Rect
  | `Stamp -> Some `Stamp
  | _ -> None

(** 当前页需要绘制的高亮/笔记标注 *)
let current_underlines () : Engine.text_annotation list =
  let dark_bg = theme_uses_dark_colors () in
  let note_underline_rgb =
    if dark_bg then (255, 125, 105) else (220, 65, 55) in
  let highlights =
    List.filter_map (fun (h : Db.highlight) ->
      if h.Db.h_end_offset > h.Db.h_start_offset then
        Some {
          Engine.ta_start = h.Db.h_start_offset;
          ta_end = h.Db.h_end_offset;
          ta_rgb = highlight_rgb h;
          ta_style = highlight_engine_style h;
        }
      else None) !page_highlights in
  let notes =
    List.map (fun (s, e) ->
      { Engine.ta_start = s; ta_end = e;
        ta_rgb = note_underline_rgb; ta_style = Engine.Mark_dotted })
      (note_underline_ranges ()) in
  let classroom =
    if !classroom_highlights_ref = [] then []
    else
      List.filter_map (fun (h : classroom_highlight) ->
        if h.chl_end <= h.chl_start then None
        else if !fixed_mode_ref && h.chl_chapter <> !engine_cur_page then None
        else
          let rgb =
            match parse_hex_color h.chl_color with
            | Some c -> c
            | None -> (80, 160, 220)
          in
          let style =
            match h.chl_style with
            | "underline" -> Engine.Mark_underline
            | "strikethrough" -> Engine.Mark_strikethrough
            | _ -> Engine.Mark_highlight
          in
          Some {
            Engine.ta_start = h.chl_start;
            ta_end = h.chl_end;
            ta_rgb = rgb;
            ta_style = style;
          }) !classroom_highlights_ref
  in
  highlights @ notes @ classroom

(** 解析 Reader 返回的固定页选区矩形列表 "x0,y0,x1,y1;..."（归一化坐标） *)
let parse_fixed_rects (raw : string) : (float * float * float * float) list =
  if raw = "" then []
  else
    String.split_on_char ';' raw
    |> List.filter_map (fun part ->
         let part = String.trim part in
         if part = "" then None
         else
           match String.split_on_char ',' part with
           | [a; b; c; d] ->
               (match float_of_string_opt a, float_of_string_opt b,
                      float_of_string_opt c, float_of_string_opt d with
                | Some x0, Some y0, Some x1, Some y1 -> Some (x0, y0, x1, y1)
                | _ -> None)
           | _ -> None)

let fixed_range_rects_for_page (ch : int) (s : int) (e : int) =
  if (not !fixed_mode_ref) || e <= s
     || ((not !fixed_continuous_ref) && (not !fixed_spread_ref)
         && ch <> !engine_cur_page) then []
  else
    match !kernel_ref with
    | Some kernel ->
        (match Kernel.request kernel "Reader"
           (Printf.sprintf "get_fixed_range_rects:%d:%d:%d" (ch + 1) s e) with
         | Some raw -> parse_fixed_rects raw
         | None -> [])
    | None -> []

(** 解析 Reader 返回的固定页链接 JSON 数组 *)
let parse_fixed_links_json (json : string) : Book_format.fixed_link array =
  try
    match Yojson.Basic.from_string json with
    | `List items ->
        items
        |> List.filter_map (function
             | `Assoc fields ->
                 let num k =
                   match List.assoc_opt k fields with
                   | Some (`Float f) -> Some f
                   | Some (`Int i) -> Some (float_of_int i)
                   | _ -> None
                 in
                 (match num "x0", num "y0", num "x1", num "y1" with
                  | Some x0, Some y0, Some x1, Some y1 ->
                      (match List.assoc_opt "kind" fields with
                       | Some (`String "goto") ->
                           (match List.assoc_opt "page" fields with
                            | Some (`Int p) when p >= 0 ->
                                Some {
                                  Book_format.fl_x0 = x0; fl_y0 = y0;
                                  fl_x1 = x1; fl_y1 = y1;
                                  fl_kind = Book_format.Fl_goto p;
                                }
                            | _ -> None)
                       | Some (`String "uri") ->
                           (match List.assoc_opt "url" fields with
                            | Some (`String u) when u <> "" ->
                                Some {
                                  Book_format.fl_x0 = x0; fl_y0 = y0;
                                  fl_x1 = x1; fl_y1 = y1;
                                  fl_kind = Book_format.Fl_uri u;
                                }
                            | _ -> None)
                       | _ -> None)
                  | _ -> None)
             | _ -> None)
        |> Array.of_list
    | _ -> [||]
  with _ -> [||]

(** 获取指定页（1-based）的链接并缓存；链接属于当前 PDF 文档，换书时清空 *)
let get_fixed_page_links_cached (page : int) : Book_format.fixed_link array =
  if page < 1 || page > !fixed_page_count_ref then [||]
  else
    match Hashtbl.find_opt fixed_links_cache page with
    | Some links -> links
    | None ->
        let links =
          match !kernel_ref with
          | Some kernel ->
              (match Kernel.request kernel "Reader"
                 (Printf.sprintf "get_fixed_page_links:%d" page) with
               | Some json -> parse_fixed_links_json json
               | None -> [||])
          | None -> [||]
        in
        Hashtbl.replace fixed_links_cache page links;
        links

(** 根据范围查找已存在的高亮/笔记：优先精确范围，其次包含在已有范围内 *)
let find_highlight_for_range (ch : int) (s : int) (e : int)
    : Db.highlight option =
  let source = if !fixed_mode_ref then !all_highlights_ref else !page_highlights in
  let exact = List.find_opt (fun (h : Db.highlight) ->
      h.Db.h_chapter_index = ch
      && h.Db.h_start_offset = s && h.Db.h_end_offset = e) source in
  match exact with
  | Some _ as r -> r
  | None ->
      List.find_opt (fun (h : Db.highlight) ->
        h.Db.h_chapter_index = ch
        && h.Db.h_end_offset > h.Db.h_start_offset
        && h.Db.h_start_offset <= s && e <= h.Db.h_end_offset) source

let find_note_for_range ?highlight_id (ch : int) (s : int) (e : int)
    : Db.note option =
  let source_notes = if !fixed_mode_ref then !all_notes_ref else !page_notes in
  let candidates =
    List.filter (fun (n : Db.note) ->
      n.Db.n_chapter_index = ch
      && n.Db.n_char_end_offset > n.Db.n_char_offset) source_notes in
  let exact = List.find_opt (fun (n : Db.note) ->
      n.Db.n_char_offset = s && n.Db.n_char_end_offset = e) candidates in
  match exact with
  | Some _ as r -> r
  | None ->
      let linked =
        match highlight_id with
        | Some hid ->
            List.find_opt (fun (n : Db.note) -> n.Db.n_highlight_id = Some hid)
              candidates
        | None -> None
      in
      match linked with
      | Some _ as r -> r
      | None ->
          List.find_opt (fun (n : Db.note) ->
            n.Db.n_char_offset <= s && e <= n.Db.n_char_end_offset) candidates
