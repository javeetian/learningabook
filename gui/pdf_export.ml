(** Render notes/highlights to a PDF with rasterized pages (no external tools).

    Pages are drawn with SDL_ttf onto an RGB surface, compressed with zlib and
    embedded as FlateDecode image XObjects in a minimal PDF 1.4 file. *)

open Tsdl

type entry = {
  page_label : string;
  kind_label : string;
  quote : string;
  note : string;
  color : (int * int * int) option;
  (* 区域批注：归一化矩形 (x0,y0,x1,y1) 与颜色；普通笔记为 None *)
  region : (float * float * float * float * (int * int * int)) option;
  region_detail : string;
}

let page_w = 1190
let page_h = 1684
let margin_x = 90
let margin_y = 90
let bottom_margin = 84
let content_w = page_w - 2 * margin_x

let luma (r, g, b) =
  0.299 *. float r +. 0.587 *. float g +. 0.114 *. float b

let readable_on (r, g, b) =
  if luma (r, g, b) < 150.0 then (255, 255, 255) else (28, 28, 28)

let is_wide_cp cp =
  (cp >= 0x1100 && cp <= 0x115F)
  || (cp >= 0x2E80 && cp <= 0x303E)
  || (cp >= 0x3041 && cp <= 0x33FF)
  || (cp >= 0x3400 && cp <= 0x4DBF)
  || (cp >= 0x4E00 && cp <= 0x9FFF)
  || (cp >= 0xA000 && cp <= 0xA4CF)
  || (cp >= 0xAC00 && cp <= 0xD7A3)
  || (cp >= 0xF900 && cp <= 0xFAFF)
  || (cp >= 0xFE30 && cp <= 0xFE4F)
  || (cp >= 0xFF00 && cp <= 0xFF60)
  || (cp >= 0xFFE0 && cp <= 0xFFE6)
  || (cp >= 0x20000 && cp <= 0x3FFFD)

let tokenize_paragraph (s : string) : (string * bool) list =
  let n = String.length s in
  let i = ref 0 in
  let word = Buffer.create 16 in
  let toks = ref [] in
  let flush_word () =
    if Buffer.length word > 0 then begin
      toks := (Buffer.contents word, false) :: !toks;
      Buffer.clear word
    end
  in
  while !i < n do
    let dec = String.get_utf_8_uchar s !i in
    let u = Uchar.utf_decode_uchar dec in
    let len = max 1 (Uchar.utf_decode_length dec) in
    let ch = String.sub s !i len in
    let cp = Uchar.to_int u in
    if cp = 0x20 || cp = 0x09 || cp = 0x0D then begin
      flush_word ();
      toks := (" ", true) :: !toks
    end else if is_wide_cp cp then begin
      flush_word ();
      toks := (ch, false) :: !toks
    end else
      Buffer.add_string word ch;
    i := !i + len
  done;
  flush_word ();
  List.rev !toks

let wrap_lines (font : Engine.font) ~(max_w : int) (text : string) : string list =
  let width s =
    try Engine.display_width font ~char_spacing:0 s with _ -> 0
  in
  let lines = ref [] in
  let add_line s = lines := s :: !lines in
  let paragraphs = String.split_on_char '\n' text in
  List.iter (fun para ->
    let para =
      let n = String.length para in
      if n > 0 && para.[n - 1] = '\r' then String.sub para 0 (n - 1) else para
    in
    if para = "" then add_line ""
    else begin
      let toks = tokenize_paragraph para in
      let line = Buffer.create 128 in
      let line_w = ref 0 in
      let flush_line () =
        if Buffer.length line > 0 then begin
          add_line (Buffer.contents line);
          Buffer.clear line;
          line_w := 0
        end
      in
      List.iter (fun (tok, is_space) ->
        let tw = width tok in
        if is_space then begin
          if Buffer.length line > 0 then begin
            Buffer.add_string line tok;
            line_w := !line_w + tw
          end
        end else if Buffer.length line > 0 && !line_w + tw > max_w then begin
          flush_line ();
          Buffer.add_string line tok;
          line_w := tw
        end else begin
          Buffer.add_string line tok;
          line_w := !line_w + tw
        end
      ) toks;
      flush_line ()
    end
  ) paragraphs;
  List.rev !lines

let zcompress (data : string) : string =
  let len = String.length data in
  let pos = ref 0 in
  let out = Buffer.create (max 256 (len / 2)) in
  Zlib.compress
    (fun buf ->
      let n = min (Bytes.length buf) (len - !pos) in
      if n > 0 then begin
        Bytes.blit_string data !pos buf 0 n;
        pos := !pos + n
      end;
      n)
    (fun buf n -> Buffer.add_subbytes out buf 0 n);
  Buffer.contents out

let draw_text (surf : Sdl.surface) (font : Engine.font)
    (x : int) (y : int) (text : string) (r, g, b) : unit =
  if text <> "" then
    match
      Tsdl_ttf.Ttf.render_utf8_blended font.Engine.ttf text
        (Sdl.Color.create ~r ~g ~b ~a:255)
    with
    | Ok src ->
        ignore (Sdl.set_surface_blend_mode src Sdl.Blend.mode_blend);
        let sw, sh = Sdl.get_surface_size src in
        let dst = Sdl.Rect.create ~x ~y ~w:sw ~h:sh in
        ignore (Sdl.blit_surface ~src None ~dst:surf (Some dst));
        Sdl.free_surface src
    | Error _ -> ()

let text_width (font : Engine.font) (s : string) =
  try Engine.display_width font ~char_spacing:0 s with _ -> 0

let create_surface () =
  let buf =
    Bigarray.Array1.create Bigarray.int8_unsigned Bigarray.c_layout
      (page_w * page_h * 3)
  in
  match
    Sdl.create_rgb_surface_with_format_from buf ~w:page_w ~h:page_h ~depth:24
      ~pitch:(page_w * 3) Sdl.Pixel.format_rgb24
  with
  | Ok surf -> (surf, buf)
  | Error (`Msg e) -> failwith e

let read_surface_rgb (buf :
    (int, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t)
    : string =
  let total = page_w * page_h * 3 in
  let out = Bytes.create total in
  for i = 0 to total - 1 do
    Bytes.unsafe_set out i (Char.chr (Bigarray.Array1.get buf i))
  done;
  Bytes.unsafe_to_string out

let make_pdf (pages : (int * int * string) list) : string =
  let n = List.length pages in
  let page_nums = List.init n (fun i -> 3 + i * 3) in
  let total_objs = 2 + n * 3 in
  let buf = Buffer.create (65536 + n * 1024) in
  let offsets = Array.make (total_objs + 1) 0 in
  Buffer.add_string buf "%PDF-1.4\n%\xE2\xE3\xCF\xD3\n";
  let add_obj num dict stream_opt =
    offsets.(num) <- Buffer.length buf;
    Buffer.add_string buf (Printf.sprintf "%d 0 obj\n" num);
    Buffer.add_string buf dict;
    (match stream_opt with
     | Some (data : string) ->
         Buffer.add_string buf "stream\n";
         Buffer.add_string buf data;
         Buffer.add_string buf "\nendstream\n"
     | None -> ());
    Buffer.add_string buf "endobj\n"
  in
  add_obj 1
    (Printf.sprintf "<< /Type /Catalog /Pages 2 0 R >>") None;
  let kids =
    String.concat " "
      (List.map (fun num -> Printf.sprintf "%d 0 R" num) page_nums)
  in
  add_obj 2
    (Printf.sprintf "<< /Type /Pages /Kids [%s] /Count %d >>" kids n) None;
  List.iteri (fun i (w, h, img_data) ->
    let pnum = 3 + i * 3 in
    let cnum = pnum + 1 in
    let inum = pnum + 2 in
    let content =
      Printf.sprintf "q 595 0 0 842 0 0 cm /Im0 Do Q\n"
    in
    add_obj pnum
      (Printf.sprintf
         "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 595 842] \
          /Resources << /XObject << /Im0 %d 0 R >> >> /Contents %d 0 R >>"
         inum cnum)
      None;
    add_obj cnum
      (Printf.sprintf "<< /Length %d >>" (String.length content))
      (Some content);
    add_obj inum
      (Printf.sprintf
         "<< /Type /XObject /Subtype /Image /Width %d /Height %d \
          /ColorSpace /DeviceRGB /BitsPerComponent 8 /Filter /FlateDecode \
          /Length %d >>"
         w h (String.length img_data))
      (Some img_data)
  ) pages;
  let xref_pos = Buffer.length buf in
  Buffer.add_string buf (Printf.sprintf "xref\n0 %d\n" (total_objs + 1));
  Buffer.add_string buf "0000000000 65535 f \n";
  for i = 1 to total_objs do
    Buffer.add_string buf (Printf.sprintf "%010d 00000 n \n" offsets.(i))
  done;
  Buffer.add_string buf
    (Printf.sprintf
       "trailer\n<< /Size %d /Root 1 0 R >>\nstartxref\n%d\n%%%%EOF\n"
       (total_objs + 1) xref_pos);
  Buffer.contents buf

(** 将笔记/高亮排版渲染为若干页 RGB 原始像素（每页 w, h, raw RGB bytes）。
    PDF 导出与系统打印共用同一套分页与绘制。 *)
let render_notes_pages ~(font_path : string)
    ~(title : string) ~(author : string) ~(exported : string)
    ~(empty_text : string) (entries : entry list)
    : ((int * int * string) list, string) result =
  try
    let title_font = Engine.open_font ~size:44 font_path in
    let heading_font = Engine.open_font ~size:28 font_path in
    let body_font = Engine.open_font ~size:24 font_path in
    let small_font = Engine.open_font ~size:20 font_path in
    let pf =
      match Sdl.alloc_format Sdl.Pixel.format_rgb24 with
      | Ok pf -> pf
      | Error (`Msg e) -> failwith e
    in
    let fill_color (surf : Sdl.surface) (rect : Sdl.rect option)
        (r, g, b) =
      let c = Sdl.map_rgb pf r g b in
      ignore (Sdl.fill_rect surf rect c)
    in
    let pages = ref [] in
    let page_number = ref 0 in
    let current = ref None in
    let finalize_current () =
      match !current with
      | None -> ()
      | Some p ->
          let surf, buf, num = p in
          let label = string_of_int num in
          let lw = text_width small_font label in
          draw_text surf small_font (page_w - margin_x - lw)
            (page_h - 50) label (130, 130, 130);
          let raw = read_surface_rgb buf in
          Sdl.free_surface surf;
          pages := (page_w, page_h, raw) :: !pages;
          current := None
    in
    let start_page () =
      finalize_current ();
      incr page_number;
      let surf, buf = create_surface () in
      fill_color surf None (255, 255, 255);
      current := Some (surf, buf, !page_number)
    in
    let get_page () =
      match !current with
      | Some (surf, buf, num) -> (surf, buf, num)
      | None -> start_page (); (match !current with Some p -> p | None -> assert false)
    in
    let page_y = ref margin_y in
    let ensure (needed : int) =
      if !page_y + needed > page_h - bottom_margin then begin
        start_page ();
        page_y := margin_y
      end
    in
    let draw_wrapped ?(bg : (int * int * int) option)
        ?(indent = 0) ?(line_gap = 4) (font : Engine.font)
        (color : int * int * int) (text : string) =
      let lines = wrap_lines font ~max_w:(content_w - indent) text in
      List.iter (fun line ->
        let lh = max 1 font.Engine.line_skip in
        ensure (lh + line_gap);
        let surf, _buf, _num = get_page () in
        let x = margin_x + indent in
        let lw = text_width font line in
        (match bg with
         | Some (r, g, b) when line <> "" ->
             fill_color surf
               (Some (Sdl.Rect.create ~x:(x - 6) ~y:!page_y
                        ~w:(lw + 12) ~h:(lh + 2)))
               (r, g, b)
         | _ -> ());
        let (cr, cg, cb) = color in
        draw_text surf font x !page_y line (cr, cg, cb);
        page_y := !page_y + lh + line_gap
      ) lines;
      if text = "" then ()
    in
    start_page ();
    (* Title block *)
    draw_wrapped ~line_gap:10 title_font (30, 30, 30) title;
    draw_wrapped ~line_gap:6 small_font (115, 115, 115)
      ((if author = "" then "" else author ^ "  ·  ") ^ exported);
    ensure 16;
    let surf, _, _ = get_page () in
    fill_color surf
      (Some (Sdl.Rect.create ~x:margin_x ~y:!page_y ~w:content_w ~h:3))
      (70, 130, 180);
    page_y := !page_y + 26;
    if entries = [] then
      draw_wrapped ~line_gap:6 body_font (100, 100, 100) empty_text
    else
      List.iter (fun (e : entry) ->
        let heading_h = heading_font.Engine.line_skip + 30 in
        let region_h = if e.region <> None then 96 else 0 in
        ensure (heading_h + 3 * body_font.Engine.line_skip + region_h);
        draw_wrapped ~line_gap:8 heading_font (50, 100, 150)
          (e.page_label ^ "  ·  " ^ e.kind_label);
        (match e.region with
         | Some (rx0, ry0, rx1, ry1, (rr, rg, rb)) ->
             let diag_w = 54 and diag_h = 76 in
             let detail_w = max 80 (content_w - diag_w - 24) in
             let lines =
               wrap_lines small_font ~max_w:detail_w e.region_detail in
             let line_skip = max 1 small_font.Engine.line_skip in
             let block_h = max diag_h (List.length lines * line_skip) + 12 in
             ensure block_h;
             let surf, _, _ = get_page () in
             let bx = margin_x and by = !page_y in
             let border = (160, 160, 160) in
             (* 小页面示意图：白底 + 细边框 + 按归一化坐标与颜色绘制区域 *)
             fill_color surf
               (Some (Sdl.Rect.create ~x:bx ~y:by ~w:diag_w ~h:diag_h))
               (255, 255, 255);
             fill_color surf
               (Some (Sdl.Rect.create ~x:bx ~y:by ~w:diag_w ~h:1)) border;
             fill_color surf
               (Some (Sdl.Rect.create ~x:bx ~y:(by + diag_h - 1)
                        ~w:diag_w ~h:1)) border;
             fill_color surf
               (Some (Sdl.Rect.create ~x:bx ~y:by ~w:1 ~h:diag_h)) border;
             fill_color surf
               (Some (Sdl.Rect.create ~x:(bx + diag_w - 1) ~y:by
                        ~w:1 ~h:diag_h)) border;
             let px0 =
               bx + max 0 (min (diag_w - 2)
                              (int_of_float (rx0 *. float diag_w))) in
             let px1 =
               bx + max 1 (min (diag_w - 1)
                              (int_of_float (rx1 *. float diag_w +. 0.5))) in
             let py0 =
               by + max 0 (min (diag_h - 2)
                              (int_of_float (ry0 *. float diag_h))) in
             let py1 =
               by + max 1 (min (diag_h - 1)
                              (int_of_float (ry1 *. float diag_h +. 0.5))) in
             let rw = max 2 (px1 - px0) and rh = max 2 (py1 - py0) in
             fill_color surf
               (Some (Sdl.Rect.create ~x:px0 ~y:py0 ~w:rw ~h:rh))
               (rr, rg, rb);
             (* 区域边框用略深的同色系线条突出位置 *)
             let dr = rr * 2 / 3 and dg = rg * 2 / 3 and db = rb * 2 / 3 in
             if rw >= 4 && rh >= 4 then begin
               fill_color surf
                 (Some (Sdl.Rect.create ~x:px0 ~y:py0 ~w:rw ~h:1)) (dr, dg, db);
               fill_color surf
                 (Some (Sdl.Rect.create ~x:px0 ~y:(py0 + rh - 1)
                          ~w:rw ~h:1)) (dr, dg, db);
               fill_color surf
                 (Some (Sdl.Rect.create ~x:px0 ~y:py0 ~w:1 ~h:rh)) (dr, dg, db);
               fill_color surf
                 (Some (Sdl.Rect.create ~x:(px0 + rw - 1) ~y:py0
                          ~w:1 ~h:rh)) (dr, dg, db)
             end;
             List.iteri (fun i line ->
               draw_text surf small_font (bx + diag_w + 18)
                 (by + 4 + i * line_skip) line (70, 70, 70)
             ) lines;
             page_y := !page_y + block_h + 4
         | None -> ());
        if String.trim e.quote <> "" then begin
          let bg_rgb =
            match e.color with Some c -> c | None -> (242, 244, 247)
          in
          let fg = readable_on bg_rgb in
          draw_wrapped ~bg:bg_rgb ~indent:8 ~line_gap:3
            body_font fg e.quote;
          page_y := !page_y + 6
        end;
        if String.trim e.note <> "" then
          draw_wrapped ~line_gap:5 body_font (32, 32, 32) e.note;
        page_y := !page_y + 26
      ) entries;
    finalize_current ();
    Sdl.free_format pf;
    Ok (List.rev !pages)
  with exn -> Error (Printexc.to_string exn)

let render_notes_pdf ~(font_path : string)
    ~(title : string) ~(author : string) ~(exported : string)
    ~(empty_text : string) (entries : entry list) : (string, string) result =
  match
    render_notes_pages ~font_path ~title ~author ~exported ~empty_text entries
  with
  | Error _ as err -> err
  | Ok pages ->
      try
        let compressed =
          List.map (fun (w, h, raw) -> (w, h, zcompress raw)) pages
        in
        Ok (make_pdf compressed)
      with exn -> Error (Printexc.to_string exn)

