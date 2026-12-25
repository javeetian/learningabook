(** 状态栏与翻页导航：状态栏文字/页码/读写进度刷新、上一页/下一页、章节跳转。 *)

open Runtime_state
open Fixed_layout
open Fixed_page_render

type host = {
  h_anchor_of_page : int -> (int * int) option;
  h_bookmark_display_page : Db.bookmark -> int;
  h_chapter_of_page : int -> int;
  h_current_book_id : unit -> string;
  h_current_page_1 : unit -> int;
  h_fixed_lazy_page_text : int -> string;
  h_is_front_cover_page : int -> bool;
  h_layout_chapter : log:bool -> int -> unit;
  h_load_book_bookmarks : Db.t -> string -> Db.bookmark list;
  h_page_of_anchor : int -> int -> int option;
  h_refresh_page_highlights : unit -> unit;
  h_refresh_page_notes : unit -> unit;
  h_reset_selection : unit -> unit;
  h_save_current_anchor : unit -> unit;
  h_update_reader_cursor : unit -> unit;
}

let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () = match !host_ref with Some h -> h | None -> failwith "status navigation host not initialized"
let h_anchor_of_page a0 = (get_host ()).h_anchor_of_page a0
let h_bookmark_display_page a0 = (get_host ()).h_bookmark_display_page a0
let h_chapter_of_page a0 = (get_host ()).h_chapter_of_page a0
let h_current_book_id () = (get_host ()).h_current_book_id ()
let h_current_page_1 () = (get_host ()).h_current_page_1 ()
let h_fixed_lazy_page_text a0 = (get_host ()).h_fixed_lazy_page_text a0
let h_is_front_cover_page a0 = (get_host ()).h_is_front_cover_page a0
let h_layout_chapter ?(log = true) i = (get_host ()).h_layout_chapter ~log i
let h_load_book_bookmarks a0 a1 = (get_host ()).h_load_book_bookmarks a0 a1
let h_page_of_anchor a0 a1 = (get_host ()).h_page_of_anchor a0 a1
let h_refresh_page_highlights () = (get_host ()).h_refresh_page_highlights ()
let h_refresh_page_notes () = (get_host ()).h_refresh_page_notes ()
let h_reset_selection () = (get_host ()).h_reset_selection ()
let h_save_current_anchor () = (get_host ()).h_save_current_anchor ()
let h_update_reader_cursor () = (get_host ()).h_update_reader_cursor ()

let status_max_lines = 2

let prev_utf8_boundary (s : string) (pos : int) : int =
  let rec loop p =
    if p <= 0 then 0
    else if (Char.code s.[p - 1]) land 0xC0 = 0x80 then loop (p - 1)
    else p - 1
  in
  loop (min pos (String.length s))

let truncate_text_with_ellipsis (font : Engine.font) ~(max_w : int)
    (s : string) : string =
  let ell = "…" in
  let ell_w = Engine.display_width font ~char_spacing:0 ell in
  if max_w <= ell_w then ell
  else
    let rec loop end_pos =
      let sub = String.sub s 0 end_pos in
      if Engine.display_width font ~char_spacing:0 sub + ell_w <= max_w
      then sub ^ ell
      else if end_pos = 0 then ell
      else loop (prev_utf8_boundary s end_pos)
    in
    loop (String.length s)

(** 按当前窗口宽度重新排版并绘制状态栏文本，返回固定的状态栏高度。
    状态栏用阅读引擎排版，CJK 长标题逐字换行，最多两行。 *)
let update_status_canvas () =
  match !status_canvas_ref, !status_font_ref with
  | Some canvas, Some font ->
      let w = max 100 !status_width_ref in
      canvas.Engine.width <- w;
      let max_w = max 80 (w - 20) in
      let lines =
        Engine.layout_text font ~max_width:max_w !status_text_ref
      in
      let lines =
        if List.length lines > status_max_lines then begin
          let rec take n = function
            | [] -> []
            | l :: rest ->
                if n <= 1 then
                  let s =
                    truncate_text_with_ellipsis font ~max_w l.Engine.text
                  in
                  [{ l with Engine.text = s;
                            width = Engine.display_width font ~char_spacing:0 s }]
                else l :: take (n - 1) rest
          in
          take status_max_lines lines
        end else lines
      in
      let lines =
        match lines with
        | [] -> [{ Engine.text = ""; width = 0; height = font.Engine.line_skip;
                   start_off = 0; end_off = 0; image = None; parts = [] }]
        | l -> l
      in
      let content_h = List.length lines * font.Engine.line_skip in
      let h = max Styles.statusbar_height
          (status_max_lines * font.Engine.line_skip + 4) in
      canvas.Engine.height <- h;
      let theme_mode = match !kernel_ref with
        | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
        | None -> `Light
      in
      let theme = Styles.get_theme theme_mode in
      let (tr, tg, tb) = theme.Styles.text_color in
      let (br, bg, bb) = theme.Styles.bg_color in
      Engine.set_canvas_bg canvas br bg bb;
      Engine.render_page ~y0:(max 0 ((h - content_h) / 2)) canvas font
        { Engine.lines = lines; total_height = content_h }
        (Tsdl.Sdl.Color.create ~r:tr ~g:tg ~b:tb ~a:255);
      h
  | _ -> !status_height_ref

let refresh_statusbar () =
  match !kernel_ref with
  | Some kernel ->
      let ctx = Kernel.get_ctx kernel in
      let total = List.length !engine_pages in
      let cur = if total = 0 then 0 else !engine_cur_page + 1 in
      let info = match ctx.Plugin_intf.current_book with
        | Some book ->
            let spread_range =
              if !fixed_mode_ref && !pdf_mode_ref && !fixed_spread_ref
                 && total > 0 then
                let cur0 = max 0 (min (total - 1) !engine_cur_page) in
                let left = (cur0 / 2) * 2 in
                let right = min (total - 1) (left + 1) in
                if right > left then Some (left, right) else None
              else None
            in
            (match spread_range with
             | Some (left, right) ->
                 let fmt = Scanf.format_from_string
                     (Locale.tr "status.page_spread") "%d %d %d %s %s" in
                 Printf.sprintf fmt (left + 1) (right + 1) total
                   book.Plugin_intf.title book.Plugin_intf.author
             | None ->
                 let fmt = Scanf.format_from_string (Locale.tr "status.page") "%d %d %s %s" in
                 Printf.sprintf fmt
                   cur total book.Plugin_intf.title book.Plugin_intf.author)
        | None -> Locale.tr "status.no_book" in
      let info = Locale.display_current info in
      status_text_ref := info;
      (match !status_canvas_ref with
       | Some _ ->
           let h = update_status_canvas () in
           if h <> !status_height_ref then begin
             status_height_ref := h;
             !relayout_ref ()
           end
       | None -> ())
  | None -> ()

let go_page delta =
  let total = List.length !engine_pages in
  if total = 0 then () else
  let new_page =
    if !fixed_mode_ref && !pdf_mode_ref && !fixed_spread_ref then
      let left = (!engine_cur_page / 2) * 2 in
      if delta > 0 then left + 2
      else if delta < 0 then left - 2
      else !engine_cur_page
    else !engine_cur_page + delta
  in
  if new_page >= 0 && new_page < total then begin
    h_reset_selection ();
    engine_cur_page := new_page;
    if !fixed_mode_ref then begin
      if !fixed_continuous_ref && !pdf_mode_ref then begin
        continuous_scroll_pending_ref := Some new_page;
        fixed_clamp_pan ()
      end else
        fixed_reset_pan ()
    end;
    h_refresh_page_highlights ();
    h_refresh_page_notes ();
    render_cur ();
    refresh_statusbar ();
    (try !thumbnails_page_changed_ref () with _ -> ());
    !refresh_notes_ref ();
    h_save_current_anchor ();
    (match !db_ref, !kernel_ref with
     | Some d, Some k ->
         let ctx = Kernel.get_ctx k in
         let book_id = match ctx.Plugin_intf.current_book with
           | Some b -> b.Plugin_intf.id | None -> "" in
         if book_id <> "" then Db.save_setting d ("page_" ^ book_id) (string_of_int new_page)
     | _ -> ());
    (match !kernel_ref with
     | Some kernel -> Kernel.go_to_page kernel (new_page + 1)
     | None -> ());
    Gui_plugin_registry.dispatch_page_change Gui_plugin_registry.default
      (new_page + 1)
  end

(** 跳转到指定页，如果目标章节未排版则立即排版 *)
let go_page_abs page =
  let total = List.length !engine_pages in
  if total = 0 then () else
  let new_page = page - 1 in
  let continuous = !fixed_mode_ref && !pdf_mode_ref && !fixed_continuous_ref in
  if new_page >= 0 && new_page < total
     && (new_page <> !engine_cur_page || continuous) then begin
    h_reset_selection ();
    (* 找到目标页属于哪个章节，未排版则立即排版 *)
    let ch_idx = ref (-1) in
    for i = Array.length !ch_page_offset - 1 downto 0 do
      if !ch_page_offset.(i) <= new_page then (ch_idx := i; ())
    done;
    (match !ch_idx with
     | i when i >= 0 && i < Array.length !ch_pages_cache ->
         if !ch_pages_cache.(i) = None then h_layout_chapter i
     | _ -> ());
    engine_cur_page := new_page;
    if !fixed_mode_ref then begin
      if continuous then begin
        continuous_scroll_pending_ref := Some new_page;
        fixed_clamp_pan ()
      end else
        fixed_reset_pan ()
    end;
    h_refresh_page_highlights ();
    h_refresh_page_notes ();
    render_cur ();
    refresh_statusbar ();
    (try !thumbnails_page_changed_ref () with _ -> ());
    !refresh_notes_ref ();
    h_save_current_anchor ();
    (match !db_ref, !kernel_ref with
     | Some d, Some k ->
         let ctx = Kernel.get_ctx k in
         let book_id = match ctx.Plugin_intf.current_book with
           | Some b -> b.Plugin_intf.id | None -> "" in
         if book_id <> "" then Db.save_setting d ("page_" ^ book_id) (string_of_int new_page)
     | _ -> ());
    (match !kernel_ref with
     | Some kernel -> Kernel.go_to_page kernel (new_page + 1)
     | None -> ());
    Gui_plugin_registry.dispatch_page_change Gui_plugin_registry.default
      (new_page + 1)
  end

let () = go_page_abs_ref := go_page_abs

(** 章节切换：delta=1 下一章，delta=-1 上一章；跳到目标章节起始页 *)
let go_chapter (delta : int) : unit =
  if !fixed_mode_ref then begin
    (* 固定版式：PageUp/PageDown 按目录（书签）条目跳转；无目录时逐页翻页 *)
    let pages =
      match !kernel_ref with
      | Some kernel ->
          (match Kernel.request kernel "Reader" "get_toc" with
           | Some raw ->
               (try
                  match Yojson.Basic.from_string raw with
                  | `List items ->
                      items
                      |> List.filter_map (function
                           | `Assoc fields ->
                               (match List.assoc_opt "page" fields with
                                | Some (`Int p) when p > 0 -> Some p
                                | _ -> None)
                           | _ -> None)
                      |> List.sort_uniq compare
                  | _ -> []
                with _ -> [])
           | None -> [])
      | None -> []
    in
    if pages = [] then go_page delta
    else begin
      let cur = !engine_cur_page + 1 in
      let target =
        if delta > 0 then List.find_opt (fun p -> p > cur) pages
        else List.fold_left (fun acc p -> if p < cur then Some p else acc) None pages
      in
      match target with
      | Some p -> go_page_abs p
      | None -> ()
    end
  end else
  let nch = Array.length !ch_page_offset in
  if nch > 0 then begin
    let starts =
      List.init nch (fun i ->
        let off = !ch_page_offset.(i) in
        let corrected =
          if i < Array.length !corrected_pages then !corrected_pages.(i)
          else off + 1
        in
        (i, max 0 (corrected - 1)))
      |> List.filter (fun (i, _) ->
        match Array.get !ch_pages_cache i with
        | Some (_ :: _) -> true
        | _ -> false)
    in
    let cur_page = !engine_cur_page in
    let cur_ch = h_chapter_of_page cur_page in
    let target =
      if h_is_front_cover_page cur_page then
        if delta > 0 then
          (match List.find_opt (fun (i, _) -> i = 0) starts with
           | Some (_, s) -> Some s
           | None -> (match starts with (_, s) :: _ -> Some s | [] -> None))
        else None
      else if delta > 0 then
        List.find_map (fun (i, s) -> if i > cur_ch then Some s else None) starts
      else
        List.fold_left (fun acc (i, s) ->
          if i < cur_ch then Some s else acc) None starts
    in
    match target with
    | Some page0 -> go_page_abs (page0 + 1)
    | None -> ()
  end
