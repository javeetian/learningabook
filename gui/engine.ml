(** Custom EPUB text layout & rendering engine.
    SDL_ttf font measurement → word-wrap → pagination → Bogue Sdl_area. *)

open Printf

(* ── Font ── *)

type font = {
  ttf : Tsdl_ttf.Ttf.font;
  size : int;
  line_skip : int;
  height : int;
}

let init_ttf =
  let done_ref = ref false in
  fun () ->
    if not !done_ref then begin
      done_ref := true;
      ignore (Tsdl_ttf.Ttf.init ())
    end

(** 枚举系统字体，返回 (显示名称, 完整路径) 列表 *)
let list_system_fonts () : (string * string) list =
  let font_dirs =
    if Sys.win32 then ["C:/Windows/Fonts"]
    else [
      "/System/Library/Fonts";
      "/System/Library/Fonts/Supplemental";
      "/usr/share/fonts";
      "/usr/local/share/fonts";
      (try Sys.getenv "HOME" ^ "/.fonts" with Not_found -> "/usr/share/fonts");
    ]
  in
  let is_font_file f =
    let lower = String.lowercase_ascii f in
    Filename.check_suffix lower ".ttf"
    || Filename.check_suffix lower ".ttc"
    || Filename.check_suffix lower ".otf"
  in
  let fonts = ref [] in
  let seen = Hashtbl.create 64 in
  List.iter (fun dir ->
    if Sys.file_exists dir && Sys.is_directory dir then
      try
        let files = Sys.readdir dir in
        Array.iter (fun f ->
          if is_font_file f then
            let name = Filename.chop_extension f in
            let path = Filename.concat dir f in
            if not (Hashtbl.mem seen name) then begin
              Hashtbl.add seen name ();
              fonts := (name, path) :: !fonts
            end
        ) files
      with Sys_error _ -> ()
  ) font_dirs;
  List.sort compare !fonts

(** 查找 assets/fonts/ 下的内置字体（跨系统统一 UI 外观） *)
let find_bundled_font () : string option =
  let dirs = ["assets/fonts"; Filename.concat (Filename.dirname Sys.executable_name) "assets/fonts"] in
  let is_font_file f =
    let lower = String.lowercase_ascii f in
    Filename.check_suffix lower ".ttf"
    || Filename.check_suffix lower ".ttc"
    || Filename.check_suffix lower ".otf"
  in
  let rec try_dirs = function
    | [] -> None
    | dir :: rest ->
        if Sys.file_exists dir && Sys.is_directory dir then
          try
            let files = Array.to_list (Sys.readdir dir) in
            match List.find_opt is_font_file files with
            | Some f -> Some (Filename.concat dir f)
            | None -> try_dirs rest
          with Sys_error _ -> try_dirs rest
        else try_dirs rest
  in
  try_dirs dirs

let default_font_path =
  match Sys.getenv_opt "EBOOK_READER_FONT" with
  | Some p -> p
  | None ->
      let candidates = [
        (* macOS *)
        "/System/Library/Fonts/Supplemental/Arial Unicode.ttf";
        "/System/Library/Fonts/STHeiti Light.ttc";
        "/System/Library/Fonts/STHeiti Medium.ttc";
        "/System/Library/Fonts/Supplemental/Songti.ttc";
        (* Windows CJK fonts *)
        "C:/Windows/Fonts/msyh.ttc";
        "C:/Windows/Fonts/msyhbd.ttc";
        "C:/Windows/Fonts/simsun.ttc";
        "C:/Windows/Fonts/mingliu.ttc";
        "C:/Windows/Fonts/msgothic.ttc";
        (* Linux CJK fonts *)
        "/usr/share/fonts/truetype/wqy/wqy-microhei.ttc";
        "/usr/share/fonts/truetype/wqy/wqy-zenhei.ttc";
        "/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc";
        "/usr/share/fonts/truetype/noto/NotoSansCJK-Regular.ttc";
      ] in
      match List.find_opt Sys.file_exists candidates with
      | Some p -> p
      | None -> "C:/Windows/Fonts/msyh.ttc"

(** UI 字体路径：优先用 assets/fonts/ 内置字体，保证跨系统中文显示一致 *)
let ui_font_path =
  match find_bundled_font () with
  | Some p -> p
  | None -> default_font_path

let open_font ?(size = 18) path : font =
  init_ttf ();
  match Tsdl_ttf.Ttf.open_font path size with
  | Ok ttf ->
      { ttf; size;
        line_skip = Tsdl_ttf.Ttf.font_line_skip ttf;
        height = Tsdl_ttf.Ttf.font_height ttf }
  | Error (`Msg msg) ->
      failwith (sprintf "Engine: cannot open font %s: %s" path msg)

let measure_width (f : font) (text : string) : int =
  if text = "" then 0
  else match Tsdl_ttf.Ttf.size_utf8 f.ttf text with
    | Ok (w, _) -> w
    | Error _ -> String.length text * (f.size / 2)

(* ── Line Layout ── *)

type line = { text : string; width : int; height : int }
type page = { lines : line list; total_height : int }

let layout_text (f : font) ~(max_width : int) (text : string) : line list =
  let lines = ref [] in
  let cur_buf = Buffer.create 256 in
  let cur_width = ref 0 in
  let space_w = measure_width f " " in

  let flush () =
    if Buffer.length cur_buf > 0 then
      let s = Buffer.contents cur_buf in
      lines := { text = s; width = measure_width f s; height = f.line_skip } :: !lines;
    Buffer.clear cur_buf;
    cur_width := 0
  in

  (* 将一个 token 追加到当前行，必要时先换行 *)
  let add_token (token : string) =
    let w = measure_width f token in
    if !cur_width = 0 then begin
      Buffer.add_string cur_buf token;
      cur_width := w
    end else if !cur_width + space_w + w <= max_width then begin
      Buffer.add_char cur_buf ' ';
      Buffer.add_string cur_buf token;
      cur_width := !cur_width + space_w + w
    end else begin
      flush ();
      Buffer.add_string cur_buf token;
      cur_width := w
    end
  in

  (* 找到 UTF-8 字符边界后的下一个位置 *)
  let next_utf8_pos (s : string) (pos : int) =
    if pos >= String.length s then pos
    else
      let c = Char.code (String.get s pos) in
      pos + (if c < 0x80 then 1
             else if c < 0xE0 then 2
             else if c < 0xF0 then 3
             else 4)
  in

  (* 向前找到最近的 UTF-8 字符边界 *)
  let rec prev_utf8_pos (s : string) (pos : int) =
    if pos <= 0 then 0
    else begin
      let maybe = pos - 1 in
      if Char.code (String.get s maybe) < 0x80 || Char.code (String.get s maybe) >= 0xC0 then
        maybe  (* 单字节 ASCII 或多字节起始字节 *)
      else
        prev_utf8_pos s maybe
    end
  in

  (* 对过长 token 折行：指数搜索 + 二分查找最大可放入前缀（UTF-8 安全） *)
  let rec break_long (token : string) =
    let len = String.length token in
    if measure_width f token <= max_width then
      add_token token
    else begin
      (* 指数搜索：找到第一个超出宽度的位置 *)
      let rec expo pos =
        if pos >= len then len
        else
          let prefix = String.sub token 0 pos in
          if measure_width f prefix <= max_width then
            expo (min (pos * 2) len)
          else
            pos
      in
      let over = expo 8 in  (* 从 8 字节开始，避免切在 UTF-8 字符中间 *)
      (* 二分查找精确断点（UTF-8 安全） *)
      let rec bsearch lo hi =
        if hi - lo <= 3 then begin
          (* 线性扫描最后几个字符边界 *)
          let rec linear p best =
            if p > hi then best
            else
              let prefix = String.sub token 0 p in
              if measure_width f prefix <= max_width then
                linear (next_utf8_pos token p) p
              else
                best
          in
          linear (next_utf8_pos token lo) lo
        end else
          let mid = (lo + hi) / 2 in
          let mid = prev_utf8_pos token mid in
          if mid <= lo then lo
          else
            let prefix = String.sub token 0 mid in
            if measure_width f prefix <= max_width then
              bsearch mid hi
            else
              bsearch lo mid
      in
      let break_at = bsearch 0 over in
      if break_at = 0 then begin
        flush ();
        break_long token
      end else begin
        let prefix = String.sub token 0 break_at in
        add_token prefix;
        let rest = String.sub token break_at (len - break_at) in
        break_long rest
      end
    end
  in

  let paragraphs = String.split_on_char '\n' text in
  List.iter (fun para ->
    let tokens = String.split_on_char ' ' para in
    List.iter (fun token ->
      if token = "" then ()
      else if measure_width f token > max_width then
        break_long token
      else
        add_token token
    ) tokens;
    flush ();
  ) paragraphs;
  List.rev !lines

let paginate ~(lines : line list) ~(viewport_height : int) : page list =
  let pages = ref [] in
  let cur_lines = ref [] in
  let cur_h = ref 0 in
  List.iter (fun l ->
    if !cur_h + l.height > viewport_height && !cur_lines <> [] then begin
      pages := { lines = List.rev !cur_lines; total_height = !cur_h } :: !pages;
      cur_lines := [l];
      cur_h := l.height
    end else begin
      cur_lines := l :: !cur_lines;
      cur_h := !cur_h + l.height
    end
  ) lines;
  if !cur_lines <> [] then
    pages := { lines = List.rev !cur_lines; total_height = !cur_h } :: !pages;
  List.rev !pages

(* ── Canvas Rendering ── *)

type canvas = {
  widget : Bogue.Widget.t;
  area : Bogue.Sdl_area.t;
  mutable width : int;
  mutable height : int;
  mutable bg_color : int * int * int;
}

let create_canvas ~(width : int) ~(height : int) () : canvas =
  let bg = Bogue.Style.of_bg (Bogue.Style.opaque_bg (255, 255, 255)) in
  let w = Bogue.Widget.sdl_area ~w:width ~h:height ~style:bg () in
  let area = Bogue.Widget.get_sdl_area w in
  { widget = w; area; width; height; bg_color = (255, 255, 255) }

let set_canvas_bg (c : canvas) (r : int) (g : int) (b : int) =
  c.bg_color <- (r, g, b)

(** 销毁并重建 canvas *)
let resize_canvas ~(width : int) ~(height : int) () : canvas =
  create_canvas ~width ~height ()

let render_page (c : canvas) (f : font) (page : page) (color : Tsdl.Sdl.color) : unit =
  let (br, bg, bb) = c.bg_color in
  Bogue.Sdl_area.clear c.area;
  (* 用背景色填充 *)
  Bogue.Sdl_area.add c.area ~name:"bg" (fun renderer ->
    ignore (Tsdl.Sdl.set_render_draw_color renderer (br) (bg) (bb) 255);
    ignore (Tsdl.Sdl.render_clear renderer));
  let y = ref 0 in
  let margin = 10 in
  List.iter (fun l ->
    let x = margin in
    let text = l.text in
    let line_y = !y in
    let line_h = l.height in
    Bogue.Sdl_area.add c.area ~name:"line" (fun renderer ->
      match Tsdl_ttf.Ttf.render_utf8_blended f.ttf text color with
      | Ok surface ->
          (match Tsdl.Sdl.create_texture_from_surface renderer surface with
           | Ok tex ->
               (match Tsdl.Sdl.query_texture tex with
                | Ok (_, _, (tw, th)) ->
                    let dst = Tsdl.Sdl.Rect.create ~x ~y:line_y ~w:tw ~h:th in
                    ignore (Tsdl.Sdl.render_copy renderer tex ~dst)
                | Error _ -> ());
               Tsdl.Sdl.destroy_texture tex
           | Error _ -> ());
          Tsdl.Sdl.free_surface surface
      | Error (`Msg e) ->
          eprintf "[Engine] render fail: %s\n%!" e);
    y := !y + line_h
  ) page.lines;
  Bogue.Sdl_area.update c.area

let widget (c : canvas) = c.widget
