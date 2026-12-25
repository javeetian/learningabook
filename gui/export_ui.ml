(** 导出/导入/文档属性/打印：Markdown 导出导入、PDF/图片/文本导出、打印当前页与笔记、文档属性。 *)

open Runtime_state
open Fixed_layout
open Ui_dialogs
open Ui_colors

external print_bitmap_files : string array -> string -> int = "caml_print_bitmap_files"

type host = {
  h_anchor_of_page : int -> (int * int) option;
  h_chapter_of_page : int -> int;
  h_page_of_anchor : int -> int -> int option;
  h_ensure_fixed_texts_loaded : unit -> unit;
  h_highlight_display_page : Db.highlight -> int;
  h_highlight_rgb : Db.highlight -> int * int * int;
  h_highlight_style_code : Db.highlight -> string;
  h_normalize_highlight_color : string -> string option;
  h_note_display_page : Db.note -> int;
  h_note_is_region : Db.note -> bool;
  h_note_page_label : int -> string;
  h_note_quote_source_text : Db.note -> string;
  h_note_region_rgb : Db.note -> int * int * int;
  h_refresh_page_highlights : unit -> unit;
  h_refresh_page_notes : unit -> unit;
  h_render_underlines_only : unit -> unit;
}

let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () = match !host_ref with Some h -> h | None -> failwith "export host not initialized"
let h_anchor_of_page x = (get_host ()).h_anchor_of_page x
let h_chapter_of_page x = (get_host ()).h_chapter_of_page x
let h_page_of_anchor a b = (get_host ()).h_page_of_anchor a b
let h_ensure_fixed_texts_loaded () = (get_host ()).h_ensure_fixed_texts_loaded ()
let h_highlight_display_page x = (get_host ()).h_highlight_display_page x
let h_highlight_rgb x = (get_host ()).h_highlight_rgb x
let h_highlight_style_code x = (get_host ()).h_highlight_style_code x
let h_normalize_highlight_color x = (get_host ()).h_normalize_highlight_color x
let h_note_display_page x = (get_host ()).h_note_display_page x
let h_note_is_region x = (get_host ()).h_note_is_region x
let h_note_page_label x = (get_host ()).h_note_page_label x
let h_note_quote_source_text x = (get_host ()).h_note_quote_source_text x
let h_note_region_rgb x = (get_host ()).h_note_region_rgb x
let h_refresh_page_highlights () = (get_host ()).h_refresh_page_highlights ()
let h_refresh_page_notes () = (get_host ()).h_refresh_page_notes ()
let h_render_underlines_only () = (get_host ()).h_render_underlines_only ()

let export_notes_markdown () =
  match !db_ref, !kernel_ref with
  | Some db, Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | None -> show_info_dialog (Locale.tr "export.no_book")
       | Some book ->
           let book_id = book.Plugin_intf.id in
           let highlights =
             try Db.get_highlights_for_book db book_id with _ -> []
           in
           let notes =
             try Db.get_notes_for_book db book_id with _ -> []
           in
           let buf = Buffer.create 4096 in
           let add_line s =
             Buffer.add_string buf s;
             Buffer.add_char buf '\n'
           in
           let quote_text text =
             let lines = String.split_on_char '\n' text in
             List.iter (fun line ->
               let len = String.length line in
               let line =
                 if len > 0 && line.[len - 1] = '\r' then
                   String.sub line 0 (len - 1)
                 else line
               in
               if String.trim line = "" then add_line ">"
               else add_line ("> " ^ line)
             ) lines
           in
           add_line ("# " ^ book.Plugin_intf.title
                     ^ Locale.tr "export.notes_suffix");
           add_line "";
           add_line (Locale.tr "export.author_label"
                     ^ book.Plugin_intf.author);
           let tm = Unix.localtime (Unix.gettimeofday ()) in
           add_line (Printf.sprintf "%s%04d-%02d-%02d %02d:%02d"
             (Locale.tr "export.time_label")
             (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1)
             tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min);
           add_line "";
           let highlights_sorted =
             List.map (fun (h : Db.highlight) ->
               ((h_highlight_display_page h, h.Db.h_start_offset), `Highlight h)
             ) highlights
           in
           let notes_sorted =
             List.map (fun (n : Db.note) ->
               ((h_note_display_page n, n.Db.n_char_offset), `Note n)
             ) notes
           in
           let items =
             List.sort (fun (k1, _) (k2, _) -> compare k1 k2)
               (highlights_sorted @ notes_sorted)
           in
           if items = [] then add_line (Locale.tr "export.empty")
           else
             List.iter (fun (_, item) ->
               match item with
               | `Highlight h ->
                   let h_page = h_highlight_display_page h in
                   add_line "";
                   add_line ("## " ^ h_note_page_label h_page
                             ^ " · " ^ Locale.tr "export.highlight_label");
                   add_line "";
                   let h_ch, h_s, h_e =
                     if h.Db.h_chapter_index >= 0
                        && h.Db.h_end_offset > h.Db.h_start_offset then
                       (Some h.Db.h_chapter_index, Some h.Db.h_start_offset,
                        Some h.Db.h_end_offset)
                     else (None, None, None)
                   in
                   add_line (Notes_import.format_anchor ~kind:"highlight"
                     ~page:h_page ?ch:h_ch ?s:h_s ?e:h_e
                     ~color:h.Db.h_color
                     ~style:(h_highlight_style_code h) ());
                   add_line "";
                   quote_text h.Db.h_text;
                   add_line ""
               | `Note n ->
                   let n_page = h_note_display_page n in
                   add_line "";
                   if h_note_is_region n then begin
                     let region_color =
                       match h_normalize_highlight_color n.Db.n_region_color with
                       | Some c -> c
                       | None -> hex_of_rgb (h_note_region_rgb n)
                     in
                     let n_ch =
                       if n.Db.n_chapter_index >= 0
                       then Some n.Db.n_chapter_index else None
                     in
                     add_line ("## " ^ h_note_page_label n_page
                               ^ " · " ^ Locale.tr "export.region_label");
                     add_line "";
                     add_line (Notes_import.format_anchor ~kind:"note"
                       ~page:n_page ?ch:n_ch
                       ~region:(n.Db.n_region_x0, n.Db.n_region_y0,
                                n.Db.n_region_x1, n.Db.n_region_y1)
                       ~color:region_color ());
                     add_line "";
                     add_line n.Db.n_content;
                     add_line ""
                   end else begin
                     add_line ("## " ^ h_note_page_label n_page
                               ^ " · " ^ Locale.tr "export.note_label");
                     add_line "";
                     let n_ch, n_s, n_e =
                       if n.Db.n_chapter_index >= 0
                          && n.Db.n_char_end_offset > n.Db.n_char_offset then
                         (Some n.Db.n_chapter_index, Some n.Db.n_char_offset,
                          Some n.Db.n_char_end_offset)
                       else if n.Db.n_chapter_index >= 0
                               && n.Db.n_char_offset >= 0 then
                         (Some n.Db.n_chapter_index, Some n.Db.n_char_offset, None)
                       else
                         match n.Db.n_highlight_id with
                         | Some hid ->
                             (match List.find_opt (fun (h : Db.highlight) ->
                                      h.Db.h_id = hid) highlights with
                              | Some h when h.Db.h_chapter_index >= 0
                                            && h.Db.h_end_offset > h.Db.h_start_offset ->
                                  (Some h.Db.h_chapter_index,
                                   Some h.Db.h_start_offset,
                                   Some h.Db.h_end_offset)
                              | _ -> (None, None, None))
                         | None -> (None, None, None)
                     in
                     add_line (Notes_import.format_anchor ~kind:"note"
                       ~page:n_page ?ch:n_ch ?s:n_s ?e:n_e ());
                     add_line "";
                     let raw_quote =
                       let q = h_note_quote_source_text n in
                       if q <> "" then q
                       else
                         match n.Db.n_highlight_id with
                         | Some hid ->
                             (match List.find_opt
                                      (fun (h : Db.highlight) -> h.Db.h_id = hid)
                                      highlights with
                              | Some h -> h.Db.h_text
                              | None -> "")
                         | None -> ""
                     in
                     if raw_quote <> "" then begin
                       quote_text raw_quote;
                       add_line ""
                     end;
                     add_line n.Db.n_content;
                     add_line ""
                   end
             ) items;
           let content = Buffer.contents buf in
           let base_of name =
             try Filename.chop_extension name with Invalid_argument _ -> name
           in
           let safe_base =
             let b = base_of (Filename.basename book.Plugin_intf.file_path) in
             if b = "" then "book" else b
           in
           let book_dir = Filename.dirname book.Plugin_intf.file_path in
           let fallback_dir =
             let d = Filename.concat (Engine.get_data_dir ()) "exports" in
             (try
                if not (Sys.file_exists d) then Unix.mkdir d 0o755
              with _ -> ());
             d
           in
           let candidates =
             if book_dir <> "" then
               [Filename.concat book_dir (safe_base ^ ".notes.md");
                Filename.concat fallback_dir (safe_base ^ ".notes.md")]
             else [Filename.concat fallback_dir (safe_base ^ ".notes.md")]
           in
           let rec write_first = function
             | [] -> Error "cannot write file"
             | path :: rest ->
                 (try
                    let oc = open_out_bin path in
                    output_string oc content;
                    close_out oc;
                    Ok path
                  with _ -> write_first rest)
           in
           (match write_first candidates with
            | Ok path ->
                show_info_dialog (Locale.tr "export.success" ^ "\n" ^ path)
            | Error msg ->
                show_info_dialog (Locale.tr "export.failed" ^ msg)))
  | _ -> show_info_dialog (Locale.tr "export.no_book")

(** 从 Markdown 文件导入高亮/笔记到当前书籍。
    优先使用导出文件中的隐藏锚点并校验原文；没有锚点或校验失败时按引用文本
    在书内搜索（兼容空白差异），按页码提示选择位置；重复条目跳过。 *)
let import_notes_markdown (path : string) =
  match !db_ref, !kernel_ref with
  | Some db, Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | None -> show_info_dialog (Locale.tr "export.no_book")
       | Some book ->
           let raw =
             try
               let ic = open_in_bin path in
               let len = in_channel_length ic in
               let s = really_input_string ic len in
               close_in ic;
               Some s
             with _ -> None
           in
           (match raw with
            | None -> show_info_dialog (Locale.tr "import.failed")
            | Some raw ->
                let entries = Notes_import.parse_markdown raw in
                if entries = [] then
                  show_info_dialog (Locale.tr "import.empty")
                else begin
                  h_ensure_fixed_texts_loaded ();
                  let texts = !ch_texts_cache in
                  let fixed = !fixed_mode_ref in
                  let has_region_entry =
                    List.exists (fun (e : Notes_import.entry) ->
                      e.Notes_import.e_kind = Notes_import.Note
                      && (match e.Notes_import.e_anchor with
                          | Some a -> a.Notes_import.a_region <> None
                          | None -> false)) entries
                  in
                  if Array.length texts = 0
                     && not (fixed && has_region_entry) then
                    show_info_dialog (Locale.tr "import.no_text")
                  else begin
                    let book_id = book.Plugin_intf.id in
                    let all_h =
                      ref (try Db.get_highlights_for_book db book_id with _ -> [])
                    in
                    let all_n =
                      ref (try Db.get_notes_for_book db book_id with _ -> [])
                    in
                    let added_h = ref 0 and added_n = ref 0 in
                    let duplicate = ref 0 and unresolved = ref 0 in
                    List.iter (fun (e : Notes_import.entry) ->
                      let hint_page =
                        match e.Notes_import.e_anchor with
                        | Some a ->
                            (match a.Notes_import.a_page with
                             | Some _ as p -> p
                             | None -> e.Notes_import.e_page)
                        | None -> e.Notes_import.e_page
                      in
                      let page_for ch start =
                        if fixed then ch + 1
                        else
                          match h_page_of_anchor ch start with
                          | Some p -> p + 1
                          | None -> Option.value hint_page ~default:1
                      in
                      match e.Notes_import.e_kind with
                      | Notes_import.Highlight ->
                          if e.Notes_import.e_quote = "" then incr unresolved
                          else
                            (match Notes_import.resolve_quote ~texts ~fixed
                                     ~chapter_of_page:h_chapter_of_page ~page_of_anchor:h_page_of_anchor
                                     ~hint_page ~anchor:e.Notes_import.e_anchor
                                     ~quote:e.Notes_import.e_quote with
                             | None -> incr unresolved
                             | Some r ->
                                 let is_dup =
                                   List.exists (fun (h : Db.highlight) ->
                                     h.Db.h_chapter_index = r.Notes_import.r_ch
                                     && h.Db.h_start_offset = r.Notes_import.r_start
                                     && h.Db.h_end_offset = r.Notes_import.r_end
                                   ) !all_h
                                 in
                                 if is_dup then incr duplicate
                                 else begin
                                   let text =
                                     let t = texts.(r.Notes_import.r_ch) in
                                     if r.Notes_import.r_start >= 0
                                        && r.Notes_import.r_end > r.Notes_import.r_start
                                        && r.Notes_import.r_end <= String.length t
                                     then String.trim
                                            (String.sub t r.Notes_import.r_start
                                               (r.Notes_import.r_end
                                                - r.Notes_import.r_start))
                                     else e.Notes_import.e_quote
                                   in
                                   let text =
                                     if text = "" then e.Notes_import.e_quote else text
                                   in
                                   let color =
                                     if Notes_import.normalize_color e.Notes_import.e_color <> None
                                     then e.Notes_import.e_color
                                     else Notes_import.default_color
                                   in
                                   let style =
                                     if Notes_import.valid_style e.Notes_import.e_style
                                     then e.Notes_import.e_style
                                     else "highlight"
                                   in
                                   let page = page_for r.Notes_import.r_ch r.Notes_import.r_start in
                                   (try
                                      ignore (Db.add_highlight
                                                ~chapter_index:r.Notes_import.r_ch
                                                ~style db book_id page
                                                r.Notes_import.r_start
                                                r.Notes_import.r_end
                                                text color);
                                      all_h := Db.get_highlights_for_book db book_id;
                                      incr added_h
                                    with _ -> incr unresolved)
                                 end)
                      | Notes_import.Note ->
                          if e.Notes_import.e_content = "" then incr unresolved
                          else
                            let region_anchor =
                              match e.Notes_import.e_anchor with
                              | Some a -> a.Notes_import.a_region
                              | None -> None
                            in
                            match region_anchor with
                            | Some (rx0, ry0, rx1, ry1) ->
                                if not fixed then incr unresolved
                                else
                                  let page_limit =
                                    if !fixed_page_count_ref > 0 then
                                      !fixed_page_count_ref
                                    else Array.length texts
                                  in
                                  let page_idx =
                                    match e.Notes_import.e_anchor with
                                    | Some a ->
                                        (match a.Notes_import.a_ch with
                                         | Some ch -> ch
                                         | None ->
                                             (match hint_page with
                                              | Some p -> p - 1
                                              | None -> -1))
                                    | None ->
                                        (match hint_page with
                                         | Some p -> p - 1
                                         | None -> -1)
                                  in
                                  if page_idx < 0
                                     || (page_limit > 0
                                         && page_idx >= page_limit) then
                                    incr unresolved
                                  else
                                    let cl v = max 0.0 (min 1.0 v) in
                                    let rx0, ry0, rx1, ry1 =
                                      let x0 = cl rx0 and y0 = cl ry0 in
                                      let x1 = cl rx1 and y1 = cl ry1 in
                                      (min x0 x1, min y0 y1,
                                       max x0 x1, max y0 y1)
                                    in
                                    if rx1 -. rx0 < 0.005
                                       || ry1 -. ry0 < 0.005 then
                                      incr unresolved
                                    else
                                      let color =
                                        match Notes_import.normalize_color
                                                e.Notes_import.e_color with
                                        | Some c -> c
                                        | None -> Notes_import.default_color
                                      in
                                      let is_dup =
                                        List.exists (fun (n : Db.note) ->
                                          h_note_is_region n
                                          && n.Db.n_chapter_index = page_idx
                                          && Float.abs (n.Db.n_region_x0 -. rx0) < 0.001
                                          && Float.abs (n.Db.n_region_y0 -. ry0) < 0.001
                                          && Float.abs (n.Db.n_region_x1 -. rx1) < 0.001
                                          && Float.abs (n.Db.n_region_y1 -. ry1) < 0.001
                                          && n.Db.n_content = e.Notes_import.e_content
                                        ) !all_n
                                      in
                                      if is_dup then incr duplicate
                                      else begin
                                        (try
                                           ignore (Db.add_region_note db book_id
                                                     (page_idx + 1) page_idx
                                                     rx0 ry0 rx1 ry1 color
                                                     e.Notes_import.e_content);
                                           all_n := Db.get_notes_for_book db book_id;
                                           incr added_n
                                         with _ -> incr unresolved)
                                      end
                            | None ->
                                let span =
                                  if e.Notes_import.e_quote <> "" then
                                    Notes_import.resolve_quote ~texts ~fixed
                                      ~chapter_of_page:h_chapter_of_page ~page_of_anchor:h_page_of_anchor
                                      ~hint_page ~anchor:e.Notes_import.e_anchor
                                      ~quote:e.Notes_import.e_quote
                                  else
                                    Notes_import.resolve_page_note ~texts ~fixed
                                      ~chapter_of_page:h_chapter_of_page ~anchor_of_page:h_anchor_of_page
                                      ~hint_page ~anchor:e.Notes_import.e_anchor
                                in
                                (match span with
                                 | None -> incr unresolved
                                 | Some r ->
                                     let end_off =
                                       if r.Notes_import.r_range then r.Notes_import.r_end
                                       else -1
                                     in
                                     let is_dup =
                                       List.exists (fun (n : Db.note) ->
                                         n.Db.n_chapter_index = r.Notes_import.r_ch
                                         && n.Db.n_char_offset = r.Notes_import.r_start
                                         && n.Db.n_char_end_offset = end_off
                                         && n.Db.n_content = e.Notes_import.e_content
                                       ) !all_n
                                     in
                                     if is_dup then incr duplicate
                                     else begin
                                       let linked =
                                         if r.Notes_import.r_range then
                                           List.find_opt (fun (h : Db.highlight) ->
                                             h.Db.h_chapter_index = r.Notes_import.r_ch
                                             && h.Db.h_start_offset = r.Notes_import.r_start
                                             && h.Db.h_end_offset = r.Notes_import.r_end
                                           ) !all_h
                                           |> Option.map (fun (h : Db.highlight) -> h.Db.h_id)
                                         else None
                                       in
                                       let page = page_for r.Notes_import.r_ch r.Notes_import.r_start in
                                       (try
                                          ignore (Db.add_note
                                                    ~chapter_index:r.Notes_import.r_ch
                                                    ~char_offset:r.Notes_import.r_start
                                                    ~char_end_offset:end_off
                                                    db book_id page linked
                                                    e.Notes_import.e_content);
                                          all_n := Db.get_notes_for_book db book_id;
                                          incr added_n
                                        with _ -> incr unresolved)
                                     end)
                    ) entries;
                    h_refresh_page_highlights ();
                    h_refresh_page_notes ();
                    h_render_underlines_only ();
                    (try !refresh_notes_ref () with _ -> ());
                    let summary =
                      try
                        Printf.sprintf
                          (Scanf.format_from_string (Locale.tr "import.done")
                             "%d %d %d %d")
                          !added_h !added_n !duplicate !unresolved
                      with _ ->
                        Printf.sprintf
                          "Import complete: %d highlights, %d notes; %d duplicates skipped; %d not located."
                          !added_h !added_n !duplicate !unresolved
                    in
                    show_info_dialog (Locale.display_current summary)
                  end
                end))
  | _ -> show_info_dialog (Locale.tr "export.no_book")

let format_file_size (n : int) : string =
  if n < 1024 then Printf.sprintf "%d B" n
  else if n < 1024 * 1024 then Printf.sprintf "%.1f KB" (float n /. 1024.0)
  else Printf.sprintf "%.2f MB" (float n /. (1024.0 *. 1024.0))

let export_candidate_paths (book : Plugin_intf.book_handle) (suffix : string)
    : string list =
  let base =
    let b = Filename.basename book.Plugin_intf.file_path in
    let b = try Filename.chop_extension b with Invalid_argument _ -> b in
    if b = "" then "book" else b
  in
  let dir = Filename.dirname book.Plugin_intf.file_path in
  let fallback = Filename.concat (Engine.get_data_dir ()) "exports" in
  (try
     if not (Sys.file_exists fallback) then Unix.mkdir fallback 0o755
   with _ -> ());
  if dir <> "" then
    [Filename.concat dir (base ^ suffix);
     Filename.concat fallback (base ^ suffix)]
  else [Filename.concat fallback (base ^ suffix)]

let write_text_first (candidates : string list) (content : string) =
  let rec loop = function
    | [] -> Error "cannot write file"
    | path :: rest ->
        (try
           let oc = open_out_bin path in
           output_string oc content;
           close_out oc;
           Ok path
         with _ -> loop rest)
  in
  loop candidates

let copy_file_to (src : string) (dst : string) : unit =
  let ic = open_in_bin src in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
      let oc = open_out_bin dst in
      Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () ->
          let buf = Bytes.create 65536 in
          let rec loop () =
            let n = input ic buf 0 65536 in
            if n > 0 then begin
              output oc buf 0 n;
              loop ()
            end
          in
          loop ()))

let copy_file_first (candidates : string list) (src : string) =
  let rec loop = function
    | [] -> Error "cannot write file"
    | path :: rest ->
        (try copy_file_to src path; Ok path with _ -> loop rest)
  in
  loop candidates

let show_document_properties () =
  match !kernel_ref with
  | None -> show_info_dialog (Locale.tr "export.no_book")
  | Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | None -> show_info_dialog (Locale.tr "export.no_book")
       | Some book ->
           let pages =
             if !fixed_mode_ref then !fixed_page_count_ref
             else List.length !engine_pages
           in
           let fmt =
             match Kernel.request k "Reader" "get_document_format" with
             | Some f when f <> "" -> String.uppercase_ascii f
             | _ ->
                 let ext = Filename.extension book.Plugin_intf.file_path in
                 if String.length ext > 1 then
                   String.uppercase_ascii
                     (String.sub ext 1 (String.length ext - 1))
                 else "?"
           in
           let size =
             try
               format_file_size
                 (Unix.stat book.Plugin_intf.file_path).Unix.st_size
             with _ -> "?"
           in
           let lines = [
             Locale.tr "docprops.title" ^ ": " ^ book.Plugin_intf.title;
             Locale.tr "docprops.author" ^ ": " ^ book.Plugin_intf.author;
             Locale.tr "docprops.format" ^ ": " ^ fmt;
             Locale.tr "docprops.pages" ^ ": " ^ string_of_int pages;
             Locale.tr "docprops.size" ^ ": " ^ size;
             Locale.tr "docprops.path" ^ ": " ^ book.Plugin_intf.file_path;
           ] in
           show_info_dialog (String.concat "\n" lines))

let fmt_page_suffix key page =
  try Printf.sprintf (Scanf.format_from_string (Locale.tr key) "%d") page
  with _ -> " - " ^ string_of_int page

let export_current_page_image () =
  if not (!fixed_mode_ref && !fixed_page_count_ref > 0) then
    show_info_dialog (Locale.tr "export.page_image_unsupported")
  else
    match !kernel_ref with
    | None -> show_info_dialog (Locale.tr "export.no_book")
    | Some k ->
        (match (Kernel.get_ctx k).Plugin_intf.current_book with
         | None -> show_info_dialog (Locale.tr "export.no_book")
         | Some book ->
             let page = !engine_cur_page + 1 in
             let src =
               match Kernel.request k "Reader"
                       (Printf.sprintf "get_fixed_page_render:%d:2000:2800" page) with
               | Some p -> p
               | None -> ""
             in
             if src = "" || not (Sys.file_exists src) then
               show_info_dialog (Locale.tr "export.failed" ^ "render failed")
             else begin
               let ext =
                 let e = Filename.extension src in
                 if e = "" then ".png" else e
               in
               let suffix = fmt_page_suffix "export.page_image_suffix" page ^ ext in
               match copy_file_first
                       (export_candidate_paths book suffix) src with
               | Ok path ->
                   show_info_dialog (Locale.tr "export.success" ^ "\n" ^ path)
               | Error msg ->
                   show_info_dialog (Locale.tr "export.failed" ^ msg)
             end)

let export_current_page_text () =
  match !kernel_ref with
  | None -> show_info_dialog (Locale.tr "export.no_book")
  | Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | None -> show_info_dialog (Locale.tr "export.no_book")
       | Some book ->
           let page = !engine_cur_page + 1 in
           let text =
             if !fixed_mode_ref then
               match Kernel.request k "Reader"
                       (Printf.sprintf "get_page_content:%d" page) with
               | Some t -> t
               | None -> ""
             else
               match List.nth_opt !engine_pages !engine_cur_page with
               | None -> ""
               | Some p ->
                   let parts =
                     List.filter_map (fun (l : Engine.line) ->
                       match l.Engine.image with
                       | Some _ -> None
                       | None ->
                           if l.Engine.parts <> [] then begin
                             let s =
                               List.fold_left (fun acc part ->
                                 match part with
                                 | Engine.LText s -> acc ^ s
                                 | Engine.LImage _ -> acc
                               ) "" l.Engine.parts
                             in
                             if s = "" then None else Some s
                           end else Some l.Engine.text
                     ) p.Engine.lines
                   in
                   String.concat "\n" parts
           in
           if String.trim text = "" then
             show_info_dialog (Locale.tr "export.page_text_empty")
           else begin
             let suffix = fmt_page_suffix "export.page_text_suffix" page ^ ".txt" in
             match write_text_first (export_candidate_paths book suffix) text with
             | Ok path ->
                 show_info_dialog (Locale.tr "export.success" ^ "\n" ^ path)
             | Error msg ->
                 show_info_dialog (Locale.tr "export.failed" ^ msg)
           end)

(** 构建笔记/高亮导出条目（PDF 导出与系统打印共用） *)
let notes_export_entries (db : Db.t) (book_id : string) : Pdf_export.entry list =
  let highlights =
    try Db.get_highlights_for_book db book_id with _ -> []
  in
  let notes =
    try Db.get_notes_for_book db book_id with _ -> []
  in
  let note_raw_quote (n : Db.note) =
    let q = h_note_quote_source_text n in
    if q <> "" then q
    else
      match n.Db.n_highlight_id with
      | Some hid ->
          (match List.find_opt
                   (fun (h : Db.highlight) -> h.Db.h_id = hid)
                   highlights with
           | Some h -> h.Db.h_text
           | None -> "")
      | None -> ""
  in
  let note_color (n : Db.note) =
    let linked =
      match n.Db.n_highlight_id with
      | Some hid ->
          List.find_opt
            (fun (h : Db.highlight) -> h.Db.h_id = hid) highlights
      | None ->
          if n.Db.n_char_end_offset > n.Db.n_char_offset then
            List.find_opt (fun (h : Db.highlight) ->
              h.Db.h_chapter_index = n.Db.n_chapter_index
              && h.Db.h_start_offset = n.Db.n_char_offset
              && h.Db.h_end_offset = n.Db.n_char_end_offset
            ) highlights
          else None
    in
    Option.map h_highlight_rgb linked
  in
  let highlight_items =
    List.map (fun (h : Db.highlight) ->
      ((h_highlight_display_page h, h.Db.h_start_offset), `Highlight h)
    ) highlights
  in
  let note_items =
    List.map (fun (n : Db.note) ->
      ((h_note_display_page n, n.Db.n_char_offset), `Note n)
    ) notes
  in
  let items =
    List.sort (fun (k1, _) (k2, _) -> compare k1 k2)
      (highlight_items @ note_items)
  in
  let region_color_hex (n : Db.note) =
    match h_normalize_highlight_color n.Db.n_region_color with
    | Some c -> c
    | None -> hex_of_rgb (h_note_region_rgb n)
  in
  let region_detail (n : Db.note) =
    Printf.sprintf "%s%.1f%%, %.1f%% - %.1f%%, %.1f%%  ·  %s"
      (Locale.tr "export.region_coords")
      (n.Db.n_region_x0 *. 100.0) (n.Db.n_region_y0 *. 100.0)
      (n.Db.n_region_x1 *. 100.0) (n.Db.n_region_y1 *. 100.0)
      (region_color_hex n)
  in
  List.map (fun (_, item) ->
    match item with
    | `Highlight h ->
        { Pdf_export.page_label =
            h_note_page_label (h_highlight_display_page h);
          kind_label = Locale.tr "export.highlight_label";
          quote = h.Db.h_text;
          note = "";
          color = Some (h_highlight_rgb h);
          region = None;
          region_detail = "" }
    | `Note n ->
        if h_note_is_region n then
          let rgb = h_note_region_rgb n in
          { Pdf_export.page_label = h_note_page_label (h_note_display_page n);
            kind_label = Locale.tr "export.region_label";
            quote = "";
            note = n.Db.n_content;
            color = Some rgb;
            region = Some (n.Db.n_region_x0, n.Db.n_region_y0,
                           n.Db.n_region_x1, n.Db.n_region_y1, rgb);
            region_detail = region_detail n }
        else
          { Pdf_export.page_label = h_note_page_label (h_note_display_page n);
            kind_label = Locale.tr "export.note_label";
            quote = note_raw_quote n;
            note = n.Db.n_content;
            color = note_color n;
            region = None;
            region_detail = "" }
  ) items

(** 把 RGB 原始像素页保存为 24 位 BMP（供系统打印多页使用） *)
let save_raw_rgb_bmp ~(w : int) ~(h : int) (raw : string) (path : string) : bool =
  let total = w * h * 3 in
  if w <= 0 || h <= 0 || String.length raw < total then false
  else begin
    let buf =
      Bigarray.Array1.create Bigarray.int8_unsigned Bigarray.c_layout total
    in
    for i = 0 to total - 1 do
      Bigarray.Array1.set buf i (Char.code raw.[i])
    done;
    match
      Tsdl.Sdl.create_rgb_surface_with_format_from buf ~w ~h ~depth:24
        ~pitch:(w * 3) Tsdl.Sdl.Pixel.format_rgb24
    with
    | Ok surf ->
        let ok =
          match Tsdl.Sdl.convert_surface_format surf Tsdl.Sdl.Pixel.format_rgb24 with
          | Ok conv ->
              let ok =
                match Tsdl.Sdl.save_bmp conv path with
                | Ok () -> true
                | Error _ -> false
              in
              Tsdl.Sdl.free_surface conv;
              ok
          | Error _ -> false
        in
        Tsdl.Sdl.free_surface surf;
        ignore (Bigarray.Array1.dim buf);
        ok
    | Error _ -> false
  end

let notes_export_meta ~(title : string) : string * string * string =
  let tm = Unix.localtime (Unix.gettimeofday ()) in
  let exported =
    Printf.sprintf "%04d-%02d-%02d %02d:%02d"
      (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1)
      tm.Unix.tm_mday tm.Unix.tm_hour tm.Unix.tm_min
  in
  let font_path =
    let p = reader_font_path () in
    if Sys.file_exists p then p else Engine.default_font_path
  in
  (font_path, title, exported)

(** 导出当前书籍的全部高亮/笔记为单文件 PDF（每页栅格化为图片并压缩嵌入 PDF） *)
let export_notes_pdf () =
  match !db_ref, !kernel_ref with
  | Some db, Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | None -> show_info_dialog (Locale.tr "export.no_book")
       | Some book ->
           let entries = notes_export_entries db book.Plugin_intf.id in
           let font_path, title, exported =
             notes_export_meta
               ~title:(book.Plugin_intf.title ^ Locale.tr "export.notes_suffix")
           in
           match
             Pdf_export.render_notes_pdf ~font_path ~title
               ~author:book.Plugin_intf.author ~exported
               ~empty_text:(Locale.tr "export.empty") entries
           with
           | Error msg ->
               show_info_dialog (Locale.tr "export.failed" ^ msg)
           | Ok pdf ->
               (match write_text_first
                        (export_candidate_paths book ".notes.pdf") pdf with
                | Ok path ->
                    show_info_dialog (Locale.tr "export.success" ^ "\n" ^ path)
                | Error msg ->
                    show_info_dialog (Locale.tr "export.failed" ^ msg)))
  | _ -> show_info_dialog (Locale.tr "export.no_book")

(** 系统打印全书笔记/高亮：复用 PDF 导出的排版分页，把每页渲染为 BMP
    后通过原生打印对话框一次打印多页 *)
let print_notes_highlights () =
  match !db_ref, !kernel_ref with
  | Some db, Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | None -> show_info_dialog (Locale.tr "export.no_book")
       | Some book ->
           let entries = notes_export_entries db book.Plugin_intf.id in
           if entries = [] then
             show_info_dialog (Locale.tr "export.empty")
           else begin
             let font_path, title, exported =
               notes_export_meta
                 ~title:(book.Plugin_intf.title ^ Locale.tr "export.notes_suffix")
             in
             match
               Pdf_export.render_notes_pages ~font_path ~title
                 ~author:book.Plugin_intf.author ~exported
                 ~empty_text:(Locale.tr "export.empty") entries
             with
             | Error msg ->
                 show_info_dialog (Locale.tr "export.failed" ^ msg)
             | Ok pages ->
                 let tmp_paths =
                   List.map (fun (w, h, _raw) ->
                     Filename.temp_file
                       (Printf.sprintf "learningabook_notes_print_%dx%d_" w h)
                       ".bmp"
                   ) pages
                 in
                 let pairs =
                   List.combine pages tmp_paths
                 in
                 let save_ok = ref true in
                 List.iter (fun ((w, h, raw), path) ->
                   if not (save_raw_rgb_bmp ~w ~h raw path) then
                     save_ok := false
                 ) pairs;
                 let code =
                   if !save_ok then
                     try
                       print_bitmap_files
                         (Array.of_list tmp_paths) title
                     with _ -> 0
                   else 0
                 in
                 List.iter (fun p -> (try Sys.remove p with _ -> ())) tmp_paths;
                 if code = 0 then
                   show_info_dialog (Locale.tr "print.failed")
           end)
  | _ -> show_info_dialog (Locale.tr "export.no_book")

(** 加密 PDF 密码输入弹窗：用 probe_open 预先验证密码，验证通过后才真正打开书籍 *)
