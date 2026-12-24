(** PDFium 后端：运行时动态加载 pdfium.dll，按需渲染页面为 PNG、提取文本层。 *)

open Book_format

type doc = int

let name = "pdfium"

let available () =
  try Pdfium_stub.available () with _ -> false

let open_document ?(password = "") (path : string) : (doc, string) result =
  if not (available ()) then
    Error "PDFium library (pdfium.dll) not found or incomplete"
  else
    (try
       Ok (if password = "" then Pdfium_stub.open_doc path
           else Pdfium_stub.open_doc_password path password)
     with
     | Failure msg -> Error msg
     | e -> Error (Printexc.to_string e))

let page_count (doc : doc) : int =
  try Pdfium_stub.page_count doc with _ -> 0

(* ── 文本层与字符框（字符框坐标归一化到页面左上原点 [0,1]） ── *)

let utf8_add (buf : Buffer.t) (cp : int) : unit =
  if cp < 0 || cp > 0x10FFFF then ()
  else if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
  else if cp < 0x800 then begin
    Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end else if cp < 0x10000 then begin
    Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end else begin
    Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end

let get_u64_le (s : string) (off : int) : int64 =
  let acc = ref 0L in
  for k = 0 to 7 do
    let byte = Int64.of_int (Char.code s.[off + k]) in
    acc := Int64.logor !acc (Int64.shift_left byte (8 * k))
  done;
  !acc

let get_double_le (s : string) (off : int) : float =
  Int64.float_of_bits (get_u64_le s off)

type raw_box = {
  rb_left : float;
  rb_right : float;
  rb_bottom : float;
  rb_top : float;
}

let box_valid (b : raw_box) : bool =
  b.rb_right > b.rb_left && b.rb_top > b.rb_bottom

(* 将 PDFium 的 UTF-16LE 字符流规范化为 fp_text，并在提供字符框时生成
   与 fp_text 字节偏移严格对齐的归一化矩形框。 *)
let extract_text_and_boxes ~(page_w : float) ~(page_h : float)
    ~(boxes : string option) (units : string) : string * fixed_text_box array =
  let n_units = String.length units / 2 in
  let unit_at i =
    Char.code units.[2 * i] lor (Char.code units.[2 * i + 1] lsl 8)
  in
  let box_at i =
    match boxes with
    | Some b when i >= 0 && (i + 1) * 32 <= String.length b ->
        let off = i * 32 in
        let l = get_double_le b off in
        let r = get_double_le b (off + 8) in
        let btm = get_double_le b (off + 16) in
        let t = get_double_le b (off + 24) in
        let bx = { rb_left = l; rb_right = r; rb_bottom = btm; rb_top = t } in
        if box_valid bx then Some bx else None
    | _ -> None
  in
  let union_box a b =
    match a, b with
    | Some x, Some y ->
        Some {
          rb_left = min x.rb_left y.rb_left;
          rb_right = max x.rb_right y.rb_right;
          rb_bottom = min x.rb_bottom y.rb_bottom;
          rb_top = max x.rb_top y.rb_top;
        }
    | Some x, None | None, Some x -> Some x
    | None, None -> None
  in
  let out = Buffer.create (String.length units) in
  let records = ref [] in
  let emit_cp cp box =
    let sb = Buffer.length out in
    utf8_add out cp;
    let eb = Buffer.length out in
    if boxes <> None && eb > sb then
      match box with
      | Some bx -> records := (sb, eb, bx) :: !records
      | None -> ()
  in
  let i = ref 0 in
  while !i < n_units do
    let u = unit_at !i in
    if u = 0 then incr i
    else if u = 13 then begin
      (* CRLF / CR 规范化为单个 LF *)
      if !i + 1 < n_units && unit_at (!i + 1) = 10 then i := !i + 2
      else incr i;
      Buffer.add_char out '\n'
    end else if u = 10 then begin
      Buffer.add_char out '\n';
      incr i
    end else if u >= 0xD800 && u <= 0xDBFF
                && !i + 1 < n_units
                && unit_at (!i + 1) >= 0xDC00
                && unit_at (!i + 1) <= 0xDFFF then begin
      let u2 = unit_at (!i + 1) in
      let cp = 0x10000 + ((u - 0xD800) lsl 10) + (u2 - 0xDC00) in
      let bx = union_box (box_at !i) (box_at (!i + 1)) in
      emit_cp cp bx;
      i := !i + 2
    end else if u >= 0xD800 && u <= 0xDFFF then begin
      emit_cp 0xFFFD (box_at !i);
      incr i
    end else begin
      emit_cp u (box_at !i);
      incr i
    end
  done;
  let untrimmed = Buffer.contents out in
  let len = String.length untrimmed in
  let is_trim c =
    let code = Char.code c in
    code = 32 || code = 12 || code = 10 || code = 13 || code = 9
  in
  let a = ref 0 in
  while !a < len && is_trim untrimmed.[!a] do incr a done;
  let b = ref (len - 1) in
  while !b >= !a && is_trim untrimmed.[!b] do decr b done;
  let trim_start = !a in
  let text =
    if !b < !a then "" else String.sub untrimmed !a (!b - !a + 1)
  in
  let trim_end = trim_start + String.length text in
  let clamp v = max 0.0 (min 1.0 v) in
  let mk_box (sb, eb, bx) =
    if eb <= trim_start || sb >= trim_end then None
    else if page_w <= 0.0 || page_h <= 0.0 then None
    else begin
      let sb' = max sb trim_start - trim_start in
      let eb' = min eb trim_end - trim_start in
      if eb' <= sb' then None
      else begin
        let x0 = clamp (bx.rb_left /. page_w) in
        let x1 = clamp (bx.rb_right /. page_w) in
        let y0 = clamp ((page_h -. bx.rb_top) /. page_h) in
        let y1 = clamp ((page_h -. bx.rb_bottom) /. page_h) in
        if x1 > x0 && y1 > y0 then
          Some {
            ftb_start = sb';
            ftb_end = eb';
            ftb_x0 = x0;
            ftb_y0 = y0;
            ftb_x1 = x1;
            ftb_y1 = y1;
          }
        else None
      end
    end
  in
  let out_boxes =
    if boxes = None then [||]
    else
      List.rev !records |> List.filter_map mk_box |> Array.of_list
  in
  (text, out_boxes)

let page_info (doc : doc) (i : int) : (fixed_page_info, string) result =
  try
    let w, h = Pdfium_stub.page_size doc i in
    let label =
      let l = try Pdfium_stub.page_label doc i with _ -> "" in
      if l <> "" then l else string_of_int (i + 1)
    in
    (* 文本层不在打开时抽取：大 PDF 由 Reader 按需调用 page_text 惰性读取 *)
    Ok {
      fp_index = i;
      fp_width = w;
      fp_height = h;
      fp_label = label;
      fp_text = "";
    }
  with
  | Failure msg -> Error msg
  | e -> Error (Printexc.to_string e)

let page_text (doc : doc) (i : int) : (string, string) result =
  try
    let w, h = Pdfium_stub.page_size doc i in
    let units = Pdfium_stub.page_units doc i in
    let text, _ =
      extract_text_and_boxes ~page_w:w ~page_h:h ~boxes:None units
    in
    Ok text
  with
  | Failure msg -> Error msg
  | e -> Error (Printexc.to_string e)

let page_layout (doc : doc) (i : int) : (fixed_text_layout, string) result =
  try
    let w, h = Pdfium_stub.page_size doc i in
    let units = Pdfium_stub.page_units doc i in
    let boxes = Pdfium_stub.page_boxes doc i in
    let _, ftl_boxes =
      extract_text_and_boxes ~page_w:w ~page_h:h ~boxes:(Some boxes) units
    in
    Ok { ftl_width = w; ftl_height = h; ftl_boxes }
  with
  | Failure msg -> Error msg
  | e -> Error (Printexc.to_string e)

let page_links (doc : doc) (i : int) : (fixed_link list, string) result =
  try
    let raw = Pdfium_stub.page_links doc i in
    let n = String.length raw in
    let get_u32_le off =
      Char.code raw.[off]
      lor (Char.code raw.[off + 1] lsl 8)
      lor (Char.code raw.[off + 2] lsl 16)
      lor (Char.code raw.[off + 3] lsl 24)
    in
    let rec loop off acc =
      if off + 37 > n then List.rev acc
      else begin
        let kind = Char.code raw.[off] in
        let field = get_u32_le (off + 1) in
        let x0 = get_double_le raw (off + 5) in
        let y0 = get_double_le raw (off + 13) in
        let x1 = get_double_le raw (off + 21) in
        let y1 = get_double_le raw (off + 29) in
        match kind with
        | 1 ->
            let l = { fl_x0 = x0; fl_y0 = y0; fl_x1 = x1; fl_y1 = y1;
                      fl_kind = Fl_goto field } in
            loop (off + 37) (l :: acc)
        | 2 ->
            if field < 0 || off + 37 + field > n then List.rev acc
            else begin
              let uri = String.sub raw (off + 37) field in
              let l = { fl_x0 = x0; fl_y0 = y0; fl_x1 = x1; fl_y1 = y1;
                        fl_kind = Fl_uri uri } in
              loop (off + 37 + field) (l :: acc)
            end
        | _ -> List.rev acc
      end
    in
    Ok (loop 0 [])
  with
  | Failure msg -> Error msg
  | e -> Error (Printexc.to_string e)

let outline (doc : doc) : fixed_outline_entry list =
  try
    let count = ref 0 in
    let max_nodes = 5000 in
    let rec siblings bm depth acc =
      if bm = 0 || depth > 32 || !count >= max_nodes then acc
      else begin
        incr count;
        let page = try Pdfium_stub.bookmark_page doc bm with _ -> -1 in
        let title = try Pdfium_stub.bookmark_title bm with _ -> "" in
        let acc =
          if page >= 0 && title <> "" then
            { fo_title = title; fo_page = page; fo_depth = depth } :: acc
          else acc
        in
        let acc = children bm (depth + 1) acc in
        let next = try Pdfium_stub.bookmark_next doc bm with _ -> 0 in
        siblings next depth acc
      end
    and children parent depth acc =
      if depth > 32 || !count >= max_nodes then acc
      else begin
        let child = try Pdfium_stub.bookmark_first doc parent with _ -> 0 in
        siblings child depth acc
      end
    in
    let top = try Pdfium_stub.bookmark_first doc 0 with _ -> 0 in
    List.rev (siblings top 0 [])
  with _ -> []

let metadata (doc : doc) : string * string =
  let get tag = try Pdfium_stub.meta doc tag with _ -> "" in
  (get "Title", get "Author")

let render_page (doc : doc) ~(page : int) ~(max_width : int)
    ~(max_height : int) : (fixed_page_image, string) result =
  try
    let png, w, h = Pdfium_stub.render doc page max_width max_height in
    Ok {
      fi_ext = ".png";
      fi_data = png;
      fi_width = w;
      fi_height = h;
    }
  with
  | Failure msg -> Error msg
  | e -> Error (Printexc.to_string e)

let clamp_byte v = max 0 (min 255 v)

let render_page_theme (doc : doc) ~(page : int) ~(max_width : int)
    ~(max_height : int) ~(theme_bg : int * int * int)
    ~(theme_fg : int * int * int) : (fixed_page_image, string) result =
  try
    let (br, bg, bb) = theme_bg in
    let (fr, fg, fb) = theme_fg in
    let theme = String.init 6 (function
      | 0 -> Char.chr (clamp_byte br)
      | 1 -> Char.chr (clamp_byte bg)
      | 2 -> Char.chr (clamp_byte bb)
      | 3 -> Char.chr (clamp_byte fr)
      | 4 -> Char.chr (clamp_byte fg)
      | _ -> Char.chr (clamp_byte fb))
    in
    let png, w, h =
      Pdfium_stub.render_theme doc page max_width max_height theme
    in
    Ok {
      fi_ext = ".png";
      fi_data = png;
      fi_width = w;
      fi_height = h;
    }
  with
  | Failure msg -> Error msg
  | e -> Error (Printexc.to_string e)

let close (doc : doc) : unit =
  try Pdfium_stub.close doc with _ -> ()

(* 快速探测：只打开并立即关闭 PDF，不读取页面/文本，用于密码校验 *)
let probe_document ?(password = "") (path : string) : (unit, string) result =
  match open_document ~password path with
  | Ok doc ->
      close doc;
      Ok ()
  | Error msg -> Error msg
