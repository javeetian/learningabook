(** 分页与章节偏移锚点：页码/章节换算、封面识别、锚点与阅读位置持久化、排版签名。 *)

open Runtime_state
open Fixed_layout

(** ── 分页 ↔ 章节字符偏移 ──
    页码会随窗口尺寸/字号变化，不能作为持久化锚点。
    用 (章节索引, 章节内字节偏移) 记录位置，再按当前排版换算成页码。 *)

let chapter_of_page (page : int) : int =
  let ch = ref 0 in
  if Array.length !ch_page_offset > 0 then
    for i = 0 to Array.length !ch_page_offset - 1 do
      if !ch_page_offset.(i) <= page then ch := i
    done;
  !ch

let page_in_chapter (ch : int) (page : int) : int =
  max 0 (page - !ch_page_offset.(ch))

(** 当前页是否为插入在最前面的独立封面页 *)
let is_front_cover_page (page : int) : bool =
  !cover_front_page_ref
  && Array.length !ch_page_offset > 0
  && chapter_of_page page = 0
  && page_in_chapter 0 page = 0

(** 全局页 -> (章节索引, 页首字符偏移) *)
let anchor_of_page (page : int) : (int * int) option =
  if Array.length !ch_page_offset = 0
     || page < 0 || page >= List.length !engine_pages
     || is_front_cover_page page
  then None
  else begin
    let ch = chapter_of_page page in
    match !ch_pages_cache.(ch) with
    | Some pages ->
        let local = page_in_chapter ch page in
        (match List.nth_opt pages local with
         | Some p ->
             let (start_off, _) = Engine.page_source_range p in
             Some (ch, start_off)
         | None -> None)
    | None -> None
  end

(** (章节索引, 字符偏移) -> 当前排版下的全局页 *)
let page_of_anchor (ch : int) (off : int) : int option =
  if ch < 0 || ch >= Array.length !ch_pages_cache then None
  else
    match !ch_pages_cache.(ch) with
    | None | Some [] -> None
    | Some pages ->
        let rec find idx = function
          | [] -> None
          | p :: rest ->
              let (_, e) = Engine.page_source_range p in
              if off < e then Some idx else find (idx + 1) rest
        in
        (match find 0 pages with
         | Some local -> Some (!ch_page_offset.(ch) + local)
         | None -> Some (!ch_page_offset.(ch) + List.length pages - 1))

let anchor_setting_key (book_id : string) = "anchor_" ^ book_id

let parse_anchor (s : string) : (int * int) option =
  match String.split_on_char ':' s with
  | [a; b] ->
      (match int_of_string_opt a, int_of_string_opt b with
       | Some ch, Some off when ch >= 0 && off >= 0 -> Some (ch, off)
       | _ -> None)
  | _ -> None

let load_saved_anchor () : (int * int) option =
  match !db_ref, !kernel_ref with
  | Some db, Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | Some book ->
           Option.bind
             (Db.load_setting db (anchor_setting_key book.Plugin_intf.id))
             parse_anchor
       | None -> None)
  | _ -> None

let reading_pos_key (book_id : string) = "reading_pos_" ^ book_id

(** 当前排版参数签名：书本内容区尺寸、上下左右边距、字号、字间距与字体。
    相同签名下分页固定，可直接恢复上次的具体页码；签名变化时回退到锚点重排。 *)
let current_layout_signature () : string =
  match !engine_canvas with
  | None -> ""
  | Some c ->
      let font_size =
        match !engine_font with
        | Some f -> f.Engine.size
        | None -> !Menubar.font_size_ref
      in
      Printf.sprintf "%dx%d|%d,%d,%d,%d|%d|%d|%d|%s"
        c.Engine.width c.Engine.height
        !Menubar.margin_left_ref !Menubar.margin_top_ref
        !Menubar.margin_right_ref !Menubar.margin_bottom_ref
        font_size !Menubar.char_spacing_ref !Menubar.line_spacing_ref
        (reader_font_path ())

let parse_reading_pos (s : string) : (int * string) option =
  try
    match Yojson.Basic.from_string s with
    | `Assoc fields ->
        let int_field k =
          match List.assoc_opt k fields with
          | Some (`Int n) -> Some n
          | _ -> None
        in
        let str_field k =
          match List.assoc_opt k fields with
          | Some (`String v) -> Some v
          | _ -> None
        in
        (match int_field "page", str_field "layout" with
         | Some page, Some layout -> Some (page, layout)
         | _ -> None)
    | _ -> None
  with _ -> None

(** 把当前页锚点/页码与排版签名写回设置；锚点用于布局变化后的重排定位，
    排版签名相同时则直接恢复到同一具体页码。 *)
let save_current_anchor () =
  match !db_ref, !kernel_ref with
  | Some db, Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | Some book ->
           let book_id = book.Plugin_intf.id in
           Db.save_setting db ("page_" ^ book_id)
             (string_of_int !engine_cur_page);
           if not !fixed_mode_ref then begin
             (match anchor_of_page !engine_cur_page with
              | Some (ch, off) ->
                  Db.save_setting db (anchor_setting_key book_id)
                    (Printf.sprintf "%d:%d" ch off)
              | None -> ());
             let pos_json =
               Yojson.Basic.to_string
                 (`Assoc [
                     ("page", `Int !engine_cur_page);
                     ("layout", `String (current_layout_signature ()));
                   ])
             in
             Db.save_setting db (reading_pos_key book_id) pos_json
           end
       | None -> ())
  | _ -> ()
