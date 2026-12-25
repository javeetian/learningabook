(** 文档会话与排版：书籍ID/句柄、流式全书排版与缓存、固定版式文本层懒加载、高亮/笔记/书签缓存刷新、封面信息与完整重排入口。 *)

open Runtime_state
open Fixed_layout
open Drawing_annotations
open Annotation_model
open Page_anchor
open Selection_model

let pdf_hand_cursor = lazy (
  match Tsdl.Sdl.create_system_cursor Tsdl.Sdl.System_cursor.hand with
  | Ok c -> Some c
  | Error _ -> None)
let pdf_region_cursor = lazy (
  match Tsdl.Sdl.create_system_cursor Tsdl.Sdl.System_cursor.crosshair with
  | Ok c -> Some c
  | Error _ -> None)
let update_reader_cursor () =
  match !reader_widget_ref with
  | None -> ()
  | Some w ->
      if !fixed_mode_ref && !fixed_tool_ref = `Hand then
        (match Lazy.force pdf_hand_cursor with
         | Some c -> (try Bogue.Widget.set_cursor w (Some c) with _ -> ())
         | None -> ())
      else if !fixed_mode_ref
              && (match !fixed_tool_ref with
                  | `Region | `Ink | `Arrow | `Rect | `Stamp -> true
                  | _ -> false) then
        (match Lazy.force pdf_region_cursor with
         | Some c -> (try Bogue.Widget.set_cursor w (Some c) with _ -> ())
         | None -> ())
      else
        (try Bogue.Widget.set_cursor w None with _ -> ())

(* 当前书籍 ID；没有打开书籍时返回空串 *)
let current_book_id () =
  match !kernel_ref with
  | Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | Some b -> b.Plugin_intf.id
       | None -> "")
  | None -> ""

(** 书籍 ID：书籍文件内容的 MD5，同一文件移动/复制到其他目录仍对应同一本书 *)
let book_id_of_path (path : string) : string =
  try Digest.to_hex (Digest.file path)
  with _ -> Digest.to_hex (Digest.string path)

(** 构建书籍句柄；打开时把旧版按路径哈希保存的笔记/进度迁移到内容哈希 ID *)
let make_book_handle (path : string) : Plugin_intf.book_handle =
  let id = book_id_of_path path in
  let legacy_id = Digest.to_hex (Digest.string path) in
  (match !db_ref with
   | Some db when legacy_id <> id ->
       (try Db.migrate_book_id db legacy_id id
        with e ->
          Printf.eprintf "[Db] book id migration failed: %s\n%!"
            (Printexc.to_string e))
   | _ -> ());
  {
    Plugin_intf.id = id;
    Plugin_intf.title = Filename.basename path;
    Plugin_intf.author = Locale.tr "default.author";
    Plugin_intf.file_path = path;
    Plugin_intf.total_pages = 1;
  }

let current_page_1 () = !engine_cur_page + 1

(** 获取全书文本 *)
let get_book_text (kernel : Kernel.t) : string =
  let ctx = Kernel.get_ctx kernel in
  match ctx.Plugin_intf.current_book with
  | None -> Locale.tr "welcome"
  | Some _ ->
      match Kernel.request kernel "Reader" "get_all_text" with
      | Some text when text <> "" -> text
      | _ -> Locale.tr "loading"

(** 排版全书 *)

(* 懒加载排版缓存 *)

(** ── 已排版流式书籍缓存（多标签切换时避免重复全书排版） ── *)
type reflow_layout_entry = {
  rle_signature : string;              (* 排版参数签名 + 封面状态 *)
  rle_ch_texts : string array;
  rle_ch_pages : Engine.page list option array;
  rle_ch_page_offset : int array;
  rle_corrected_pages : int array;
  rle_engine_pages : Engine.page list;
}

let reflow_layout_cache : (string, reflow_layout_entry) Hashtbl.t =
  Hashtbl.create 8
let reflow_layout_cache_order : string list ref = ref []
let reflow_layout_cache_max = 4

let touch_reflow_layout_cache key =
  reflow_layout_cache_order :=
    key :: List.filter (fun k -> k <> key) !reflow_layout_cache_order;
  let rec trim keys =
    if List.length keys > reflow_layout_cache_max then
      match List.rev keys with
      | oldest :: rest_rev ->
          Hashtbl.remove reflow_layout_cache oldest;
          trim (List.rev rest_rev)
      | [] -> []
    else keys
  in
  reflow_layout_cache_order := trim !reflow_layout_cache_order

let store_reflow_layout_cache key signature =
  let entry = {
    rle_signature = signature;
    rle_ch_texts = !ch_texts_cache;
    rle_ch_pages = !ch_pages_cache;
    rle_ch_page_offset = !ch_page_offset;
    rle_corrected_pages = !corrected_pages;
    rle_engine_pages = !engine_pages;
  } in
  Hashtbl.replace reflow_layout_cache key entry;
  touch_reflow_layout_cache key

let restore_reflow_layout_cache key signature =
  match Hashtbl.find_opt reflow_layout_cache key with
  | Some e when e.rle_signature = signature ->
      ch_texts_cache := e.rle_ch_texts;
      ch_pages_cache := e.rle_ch_pages;
      ch_page_offset := e.rle_ch_page_offset;
      corrected_pages := e.rle_corrected_pages;
      engine_pages := e.rle_engine_pages;
      touch_reflow_layout_cache key;
      true
  | _ -> false

(** 排版单章，更新全局状态 *)
let layout_chapter ?(log = true) (i : int) : unit =
  if i >= 0 && i < Array.length !ch_texts_cache then begin
    match !engine_font, !engine_canvas with
    | Some font, Some canvas ->
        let t0 = Unix.gettimeofday () in
        let margin_l = !Menubar.margin_left_ref in
        let margin_r = !Menubar.margin_right_ref in
        let margin_t = !Menubar.margin_top_ref in
        let margin_b = !Menubar.margin_bottom_ref in
        let max_w = max 100 (canvas.Engine.width - margin_l - margin_r) in
        let vp_h = max 40 (canvas.Engine.height - margin_t - margin_b) in
        let text = !ch_texts_cache.(i) in
        let line_h = font.Engine.line_skip + !Menubar.line_spacing_ref in
        let image_reserve = 2 * line_h + 8 in
        let lines = Engine.layout_text
            ~char_spacing:!Menubar.char_spacing_ref
            ~line_spacing:!Menubar.line_spacing_ref
            ~max_image_height:(max 40 (vp_h - image_reserve)) font ~max_width:max_w text in
        let t1 = Unix.gettimeofday () in
        let pages = Engine.paginate ~lines ~viewport_height:vp_h in
        let pages =
          if !cover_front_page_ref && i = 0 then
            { Engine.lines = []; total_height = 0 } :: pages
          else pages
        in
        let t2 = Unix.gettimeofday () in
        if log then
          Printf.eprintf "[Layout] ch%d layout_text:%.3fs paginate:%.3fs lines:%d pages:%d text_len:%d\n%!"
            i (t1 -. t0) (t2 -. t1) (List.length lines) (List.length pages) (String.length text);
        let insert_at = ref 0 in
        for j = 0 to i - 1 do
          match !ch_pages_cache.(j) with
          | Some prev_pages -> insert_at := !insert_at + List.length prev_pages
          | None -> ()
        done;
        let old_len = match !ch_pages_cache.(i) with Some p -> List.length p | None -> 0 in
        let before = List.filteri (fun idx _ -> idx < !insert_at) !engine_pages in
        let after = List.filteri (fun idx _ -> idx >= !insert_at + old_len) !engine_pages in
        engine_pages := before @ pages @ after;
        !ch_pages_cache.(i) <- Some pages;
        let offset = ref 0 in
        let new_offsets = Array.make (Array.length !ch_texts_cache) 0 in
        let new_corrected = Array.make (Array.length !ch_texts_cache) 0 in
        for j = 0 to Array.length !ch_texts_cache - 1 do
          new_offsets.(j) <- !offset;
          new_corrected.(j) <-
            !offset + 1 + (if j = 0 && !cover_front_page_ref then 1 else 0);
          (match !ch_pages_cache.(j) with
           | Some p -> offset := !offset + List.length p
           | None -> offset := !offset + 2)
        done;
        ch_page_offset := new_offsets;
        corrected_pages := new_corrected
    | _ -> ()
  end

(* 固定版式文本层按需惰性加载：只请求当前页，缓存到 ch_texts_cache *)
let fixed_lazy_page_text (idx : int) : string =
  if idx < 0 then ""
  else if idx < Array.length !ch_texts_cache && !ch_texts_cache.(idx) <> "" then
    !ch_texts_cache.(idx)
  else begin
    let text =
      match !kernel_ref with
      | Some kernel ->
          (match Kernel.request kernel "Reader"
                   (Printf.sprintf "get_fixed_page_text:%d" (idx + 1)) with
           | Some s -> s
           | None -> "")
      | None -> ""
    in
    if idx >= Array.length !ch_texts_cache then begin
      let old = !ch_texts_cache in
      let n = max (idx + 1) (max 0 !fixed_page_count_ref) in
      let arr = Array.make n "" in
      Array.blit old 0 arr 0 (min (Array.length old) n);
      ch_texts_cache := arr
    end;
    if idx < Array.length !ch_texts_cache then
      !ch_texts_cache.(idx) <- text;
    text
  end

(** 导入笔记时需要全文搜索：固定版式此时才按需加载全部页文本 *)
let ensure_fixed_texts_loaded () : unit =
  if !fixed_mode_ref then
    match !kernel_ref with
    | Some kernel ->
        (match Kernel.request kernel "Reader" "get_chapter_texts" with
         | Some raw ->
             let arr =
               if raw = "" then [||]
               else Array.of_list (String.split_on_char '\x00' raw)
             in
             if Array.length arr > 0 then ch_texts_cache := arr
         | None -> ())
    | None -> ()

let refresh_page_highlights () =
  if not (plugin_enabled "Notes") then begin
    all_highlights_ref := [];
    page_highlights := []
  end else
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      (try
         let ch, pstart, pend =
           if !fixed_mode_ref then
             let text = fixed_lazy_page_text !engine_cur_page in
             (!engine_cur_page, 0, String.length text)
           else
             let ch = chapter_of_page !engine_cur_page in
             let (pstart, pend) = current_page_source_range () in
             (ch, pstart, pend)
         in
         let page1 = current_page_1 () in
         let all = Db.get_highlights_for_book db (current_book_id ()) in
         all_highlights_ref := all;
         page_highlights :=
           all
           |> List.filter (fun (h : Db.highlight) ->
                if h.Db.h_chapter_index >= 0 then
                  h.Db.h_chapter_index = ch
                  && h.Db.h_start_offset < pend
                  && h.Db.h_end_offset > pstart
                else
                  h.Db.h_page = page1
                  && h.Db.h_end_offset > h.Db.h_start_offset)
       with e ->
         Printf.eprintf "[Highlight] load failed: %s\n%!" (Printexc.to_string e);
         all_highlights_ref := [];
         page_highlights := [])
  | _ ->
      all_highlights_ref := [];
      page_highlights := []

let highlight_display_page (h : Db.highlight) : int =
  if h.Db.h_chapter_index >= 0 then
    if !fixed_mode_ref then h.Db.h_chapter_index + 1
    else
      match page_of_anchor h.Db.h_chapter_index h.Db.h_start_offset with
      | Some p -> p + 1
      | None -> max 1 h.Db.h_page
  else max 1 h.Db.h_page

(** 书签在当前排版下的显示页码：优先使用稳定锚点换算，旧书签回退到保存页码 *)
let bookmark_display_page (bm : Db.bookmark) : int =
  if bm.Db.bm_chapter_index >= 0 then
    if !fixed_mode_ref then bm.Db.bm_chapter_index + 1
    else
      match page_of_anchor bm.Db.bm_chapter_index bm.Db.bm_char_offset with
      | Some p -> p + 1
      | None -> max 1 bm.Db.bm_page
  else max 1 bm.Db.bm_page

(** 读取当前书籍书签，按当前排版下的页码排序（旧版仅记录页码的书签仍按页码显示） *)
let load_book_bookmarks (db : Db.t) (book_id : string) : Db.bookmark list =
  let list = Db.get_bookmarks_for_book db book_id in
  List.sort (fun (a : Db.bookmark) (b : Db.bookmark) ->
    let pa = bookmark_display_page a and pb = bookmark_display_page b in
    if pa <> pb then compare pa pb else compare a.Db.bm_id b.Db.bm_id
  ) list

(** 读取当前书籍的图形标注缓存 *)
let refresh_annotations () : unit =
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      (try
         all_annotations_ref := Db.get_annotations_for_book db (current_book_id ())
       with e ->
         Printf.eprintf "[Annotation] load failed: %s\n%!"
           (Printexc.to_string e);
         all_annotations_ref := [])
  | _ -> all_annotations_ref := []

(** 刷新当前页笔记缓存；旧笔记按当前排版回填锚点 *)
let refresh_page_notes () =
  if not (plugin_enabled "Notes") then begin
    all_notes_ref := [];
    page_notes := []
  end else begin
  refresh_annotations ();
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      (try
         let notes = Db.get_notes_for_book db (current_book_id ()) in
         let changed = ref false in
         if not !fixed_mode_ref then
           List.iter (fun (n : Db.note) ->
             if n.Db.n_chapter_index < 0 then begin
               let page0 = max 0 (n.Db.n_page - 1) in
               match anchor_of_page page0 with
               | Some (ch, off) ->
                   Db.update_note_anchor db n.Db.n_id ch off;
                   changed := true
               | None -> ()
             end
           ) notes;
         let notes =
           if !changed then Db.get_notes_for_book db (current_book_id ())
           else notes in
         all_notes_ref := notes;
         let ch, pstart, pend =
           if !fixed_mode_ref then
             let text = fixed_lazy_page_text !engine_cur_page in
             (!engine_cur_page, 0, String.length text)
           else
             let ch = chapter_of_page !engine_cur_page in
             let (pstart, pend) = current_page_source_range () in
             (ch, pstart, pend)
         in
         let page1 = current_page_1 () in
         page_notes :=
           List.filter (fun (n : Db.note) ->
             if n.Db.n_chapter_index >= 0 then
               if n.Db.n_char_end_offset > n.Db.n_char_offset then
                 n.Db.n_chapter_index = ch
                 && n.Db.n_char_offset < pend
                 && n.Db.n_char_end_offset > pstart
               else
                 n.Db.n_chapter_index = ch
                 && n.Db.n_char_offset >= pstart
                 && (n.Db.n_char_offset < pend
                     || (pstart = pend && n.Db.n_char_offset = pstart))
             else n.Db.n_page = page1) notes
       with e ->
         Printf.eprintf "[Notes] load failed: %s\n%!" (Printexc.to_string e);
         all_notes_ref := [];
         page_notes := [])
  | _ ->
      all_notes_ref := [];
      page_notes := []
  end

(** 取消/离开正在编辑的新建空白笔记时，如果还没保存就删除它 *)
let cleanup_new_note () =
  match !new_note_editing_id, !editing_note_id with
  | Some nid, Some eid when nid = eid ->
      (match !db_ref with
       | Some db -> (try Db.delete_note db nid with _ -> ())
       | None -> ());
      (match !focused_note_id with
       | Some fid when fid = nid -> focused_note_id := None
       | _ -> ());
      new_note_editing_id := None;
      note_edit_draft := None;
      refresh_page_notes ()
  | _ ->
      new_note_editing_id := None;
      note_edit_draft := None

let () = cleanup_new_note_ref := cleanup_new_note

(** 从 Reader 插件获取封面图片路径与封面章节索引 *)
let refresh_cover_info (kernel : Kernel.t) : unit =
  let cover_path =
    match Kernel.request kernel "Reader" "get_cover_image" with
    | Some p when p <> "" && Sys.file_exists p -> Some p
    | _ -> None
  in
  cover_image_path_ref := cover_path;
  cover_chapter_index_ref :=
    (match Kernel.request kernel "Reader" "get_cover_chapter" with
     | Some s ->
         (match int_of_string_opt s with Some i -> i | None -> -1)
     | None -> -1);
  cover_front_page_ref :=
    cover_path <> None &&
    (match Kernel.request kernel "Reader" "get_cover_front" with
     | Some "1" -> true
     | _ -> false)

let do_full_layout ?(book_changed = false) ?(save_anchor = true) () = (* 执行完整的重新排版：读取所有章节文本，逐章排版，恢复阅读位置 *)
  let t_total0 = Unix.gettimeofday () in (* 记录排版开始时间，用于最终性能日志 *)
  let old_total = List.length !engine_pages in (* 排版前已有的页面总数 *)
  let saved_page = if old_total > 0 && not book_changed then !engine_cur_page (* 如果已有页面，直接记住当前页码 *)
    else match !db_ref, !kernel_ref with (* 否则尝试从数据库恢复上次阅读位置 *)
      | Some d, Some k -> (* 数据库和内核都可用时 *)
          let ctx = Kernel.get_ctx k in (* 获取内核上下文 *)
          let book_id = match ctx.Plugin_intf.current_book with (* 获取当前打开的书籍 ID *)
            | Some b -> b.Plugin_intf.id | None -> "" in (* 有书则取 ID，无书则为空字符串 *)
          if book_id <> "" then (* 如果存在有效的书籍 ID *)
            match Db.load_setting d ("page_" ^ book_id) with (* 从数据库加载该书的上次阅读页码 *)
            | Some s -> (try int_of_string s with _ -> 0) | None -> 0 (* 解析为整数，失败则默认 0 *)
          else 0 (* 无书籍 ID 则页码为 0 *)
      | _ -> 0 in (* 数据库或内核不可用时页码为 0 *)
  (* 重排前先记住当前页对应的稳定锚点；换书时不能使用旧书的当前页 *)
  let restore_anchor =
    let live_anchor =
      if (not book_changed) && old_total > 0
      then anchor_of_page !engine_cur_page
      else None in
    match live_anchor with
    | Some _ -> live_anchor
    | None -> load_saved_anchor () in
  match !kernel_ref with (* 检查内核引用是否可用 *)
  | Some kernel -> (* 内核可用 *)
      let fixed =
        match Kernel.request kernel "Reader" "get_document_kind" with
        | Some "fixed" -> true
        | _ -> false
      in
      if fixed then begin
        (* 固定版式文档：用空页占位，页数/目录/页面图像由 Reader 管理 *)
        let total =
          match Kernel.request kernel "Reader" "get_fixed_page_count" with
          | Some s -> (match int_of_string_opt s with Some n -> max 0 n | None -> 0)
          | None ->
              (match Kernel.request kernel "Reader" "get_page_count" with
               | Some s -> int_of_string_opt s |> Option.value ~default:0
               | None -> 0)
        in
        let was_pdf = !pdf_mode_ref in
        let was_fixed = !fixed_mode_ref in
        let fmt =
          match Kernel.request kernel "Reader" "get_document_format" with
          | Some f -> f
          | None -> ""
        in
        let is_pdf = fmt = "pdf" in
        pdf_mode_ref := is_pdf;
        let mode_changed = was_pdf <> is_pdf || not was_fixed in
        fixed_mode_ref := true;
        fixed_page_count_ref := total;
        if book_changed then begin
          clear_fixed_links_cache ();
          cancel_fixed_prefetch ();
          cancel_fixed_highres ();
          fixed_render_path_ref := "";
          fixed_render_page_ref := -1;
          fixed_last_actual_dims_ref := None;
          Hashtbl.clear fixed_page_last_render;
          region_draft_ref := None;
          drawing_draft_ref := None;
          drawing_drag_id_ref := None;
          selected_drawing_id_ref := None;
          all_annotations_ref := [];
          fixed_tool_ref := `Select;
          fixed_rotation_ref := 0;
          fixed_zoom_ref := 1.0;
          fixed_fit_ref := Engine.Fit_page;
          fixed_continuous_ref := false;
          fixed_spread_ref := false;
          fixed_spread_geom_ref := [||];
          continuous_scroll_ref := 0.0;
          continuous_scroll_pending_ref := None;
          fixed_page_sizes_ref := [||];
          fixed_continuous_geom_ref := [||];
          continuous_last_canvas_ref := None;
          if is_pdf then
            (match !db_ref, (Kernel.get_ctx kernel).Plugin_intf.current_book with
             | Some db, Some book ->
                 (match Db.load_setting db ("pdf_view_" ^ book.Plugin_intf.id) with
                  | Some raw ->
                      (try
                         match Yojson.Basic.from_string raw with
                         | `Assoc fields ->
                             let str k default =
                               match List.assoc_opt k fields with
                               | Some (`String v) -> v
                               | _ -> default
                             in
                             let int k default =
                               match List.assoc_opt k fields with
                               | Some (`Int v) -> v
                               | _ -> default
                             in
                             let flt k default =
                               match List.assoc_opt k fields with
                               | Some (`Float v) -> v
                               | Some (`Int v) -> float_of_int v
                               | _ -> default
                             in
                             let bool k default =
                               match List.assoc_opt k fields with
                               | Some (`Bool v) -> v
                               | _ -> default
                             in
                             let fit_name = str "fit" "fit_page" in
                             let zoom = max 0.25 (min 8.0 (flt "zoom" 1.0)) in
                             fixed_fit_ref :=
                               (match fit_name with
                                | "fit_width" -> Engine.Fit_width
                                | "actual" -> Engine.Fit_actual
                                | "zoom" -> fixed_zoom_ref := zoom; Engine.Fit_zoom zoom
                                | _ -> Engine.Fit_page);
                             fixed_zoom_ref := zoom;
                             let rot = int "rotation" 0 in
                             fixed_rotation_ref := ((rot / 90 * 90) mod 360 + 360) mod 360;
                             fixed_tool_ref :=
                               (match str "tool" "select" with
                                | "hand" -> `Hand
                                | "region" -> `Region
                                | "ink" -> `Ink
                                | "arrow" -> `Arrow
                                | "rect" -> `Rect
                                | "stamp" -> `Stamp
                                | _ -> `Select);
                             let spread = is_pdf && bool "spread" false in
                             let continuous = is_pdf && bool "continuous" false in
                             fixed_spread_ref := spread;
                             fixed_continuous_ref := continuous && not spread
                         | _ -> ()
                       with _ -> ())
                  | None -> ())
             | _ -> ())
        end;
        fixed_reset_pan ();
        update_reader_cursor ();
        if book_changed || mode_changed then !document_mode_changed_ref ();
        refresh_cover_info kernel;
        (* 固定版式文本层惰性加载：打开时不再一次性抽取全书文本 *)
        ch_texts_cache := (if total <= 0 then [||] else Array.make total "");
        ch_pages_cache := [||];
        ch_page_offset := [||];
        corrected_pages := [||];
        engine_pages :=
          List.init total (fun _ -> { Engine.lines = []; total_height = 0 });
        let target =
          if total <= 0 then 0
          else if old_total > 0 && not book_changed then
            max 0 (min !engine_cur_page (total - 1))
          else
            max 0 (min saved_page (total - 1))
        in
        engine_cur_page := target;
        fixed_view_rect_ref := None;
        if !fixed_continuous_ref && !pdf_mode_ref then begin
          continuous_scroll_ref := 0.0;
          continuous_scroll_pending_ref := Some target
        end else
          continuous_scroll_pending_ref := None;
        refresh_page_highlights ();
        refresh_page_notes ();
        Printf.eprintf "[Layout] do_full_layout fixed pages:%d page:%d total:%.3fs
%!"
          total (target + 1) (Unix.gettimeofday () -. t_total0);
        if save_anchor then save_current_anchor ()
      end else begin
        let was_pdf = !pdf_mode_ref in
        let was_fixed = !fixed_mode_ref in
        pdf_mode_ref := false;
        fixed_mode_ref := false;
        fixed_page_count_ref := 0;
        fixed_tool_ref := `Select;
        fixed_rotation_ref := 0;
        fixed_zoom_ref := 1.0;
        fixed_fit_ref := Engine.Fit_page;
        fixed_continuous_ref := false;
        fixed_spread_ref := false;
        fixed_spread_geom_ref := [||];
        continuous_scroll_ref := 0.0;
        continuous_scroll_pending_ref := None;
        fixed_page_sizes_ref := [||];
        fixed_continuous_geom_ref := [||];
        continuous_last_canvas_ref := None;
        fixed_view_rect_ref := None;
        fixed_reset_pan ();
        update_reader_cursor ();
        if was_pdf || was_fixed then !document_mode_changed_ref ();
        refresh_cover_info kernel;
        let reflow_book_id =
          match (Kernel.get_ctx kernel).Plugin_intf.current_book with
          | Some b -> b.Plugin_intf.id
          | None -> ""
        in
        let reflow_sig =
          current_layout_signature ()
          ^ (if !cover_front_page_ref then "|cf" else "")
          ^ (if !cover_image_path_ref <> None then "|cov" else "")
          ^ (match !cover_chapter_index_ref with
             | i when i >= 0 -> "|ci" ^ string_of_int i
             | _ -> "")
        in
        let restore_layout_position () =
          let total = List.length !engine_pages in
          if total > 0 then begin
            let target =
              match restore_anchor with
              | Some (ch, off) ->
                  (match page_of_anchor ch off with
                   | Some p -> p
                   | None -> saved_page)
              | None -> saved_page
            in
            engine_cur_page := min target (max 0 (total - 1));
            refresh_page_highlights ();
            refresh_page_notes ();
            if save_anchor then save_current_anchor ()
          end
        in
        if reflow_book_id <> ""
           && restore_reflow_layout_cache reflow_book_id reflow_sig then begin
          Printf.eprintf
            "[Layout] do_full_layout cache hit: chapters:%d pages:%d total:%.3fs\n%!"
            (Array.length !ch_texts_cache) (List.length !engine_pages)
            (Unix.gettimeofday () -. t_total0);
          restore_layout_position ()
        end else
        (match Kernel.request kernel "Reader" "get_chapter_texts" with (* 向 Reader 插件请求所有章节的文本 *)
       | Some raw -> (* 成功获取到原始文本数据 *)
           (try (* 捕获排版过程中可能出现的任何异常 *)
              let t_raw = Unix.gettimeofday () in (* 记录接收到原始文本的时间 *)
              let texts = if raw = "" then [] else String.split_on_char '\x00' raw in (* 按 null 字符分割原始文本得到各章节文本列表，空字符串则返回空列表 *)
              let n = List.length texts in (* 章节总数 *)
              Printf.eprintf "[Layout] split raw:%.3fs raw_len:%d chapters:%d\n%!" (* 输出分割阶段的耗时日志 *)
                (Unix.gettimeofday () -. t_raw) (String.length raw) n; (* 计算分割耗时、原始文本长度、章节数 *)
              ch_texts_cache := Array.of_list texts; (* 将章节文本列表转为数组缓存，方便按索引快速访问 *)
              ch_pages_cache := Array.make n None; (* 初始化每章排版结果缓存数组，初始值为 None 表示尚未排版 *)
              ch_page_offset := Array.make n 0; (* 初始化每章在全局页面列表中的起始偏移量数组，全部为 0 *)
              engine_pages := []; (* 清空全局页面列表，layout_chapter 会逐步追加新页面 *)
              corrected_pages := Array.make n 0; (* 初始化每章校正后的页面数数组，全部为 0 *)
              if n > 0 then begin (* 如果存在至少一个章节 *)
                layout_chapter 0; (* 首先排版第 0 章（第一章），确保首页尽快可用 *)
                let target_ch = if saved_page > 0 && (match !ch_pages_cache.(0) with Some p -> List.length p > 0 | None -> false) then (* 如果保存的页码有效且第 0 章已排版出页面 *)
                  let ch0_pages = match !ch_pages_cache.(0) with Some p -> List.length p | None -> 1 in (* 获取第 0 章的页面数，None 时默认 1 防止除零 *)
                  min (saved_page / (max 1 ch0_pages)) (n - 1) (* 用保存页码除以每章页数估算目标章节，并限制在有效范围内 *)
                else 0 in (* 无法估算时目标章节为 0 *)
                (* 同步排版所有章节，无后台延迟 *)
                let skip_ch = if target_ch > 1 then target_ch else -1 in
                let rec bg_layout j = (* 定义递归函数，从章节 j 开始依次排版剩余所有章节 *)
                  if j < n then begin (* 如果章节索引未超出范围 *)
                    if j <> skip_ch then layout_chapter j; (* 跳过已优先排版过的目标章节 *)
                    bg_layout (j + 1) (* 递归排版下一章 *)
                  end
                in
                if target_ch > 1 then begin (* 如果目标章节在更后面（大于第 1 章） *)
                  layout_chapter target_ch; (* 优先排版目标章节，让用户能更快跳转到上次阅读位置 *)
                  bg_layout 1 (* 然后从第 1 章开始排版其余章节 *)
                end else
                  bg_layout 1 (* 目标章节靠前时直接从第 1 章顺序排版 *)
              end;
              let total = List.length !engine_pages in (* 排版完成后的总页数 *)
              Printf.eprintf "[Layout] do_full_layout total:%.3fs chapters:%d pages:%d\n%!" (* 输出完整排版的总耗时日志 *)
                (Unix.gettimeofday () -. t_total0) n total; (* 计算总耗时、章节数、总页数 *)
              if reflow_book_id <> "" then
                store_reflow_layout_cache reflow_book_id reflow_sig;
              restore_layout_position ()
           with e -> (* 捕获排版过程中的任何异常 *)
             Printf.eprintf "[Layout] do_full_layout ERROR: %s\n%!" (Printexc.to_string e)) (* 将异常信息输出到 stderr *)
       | None -> ()) (* Kernel.request 返回 None 表示获取章节文本失败，静默跳过 *)
      end
  | None -> () (* kernel_ref 为 None 表示内核未初始化，静默跳过 *)
