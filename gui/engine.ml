(** Custom EPUB text layout & rendering engine.
    SDL_ttf font measurement → word-wrap → pagination → Bogue Sdl_area. *)

open Printf

(* ── Font ── *)

type font = {
  id : int;  (* 区分不同字体/字号的缓存键 *)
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

(** 获取数据目录（与 main.ml 的 get_data_dir 保持一致） *)
let get_data_dir () =
  match Sys.getenv_opt "EBOOK_READER_DATA" with
  | Some p -> p
  | None ->
      let home =
        match Sys.getenv_opt "USERPROFILE" with
        | Some p -> p
        | None ->
            (try Sys.getenv "HOME" with Not_found ->
             try Sys.getenv "HOMEPATH" with Not_found -> ".")
      in
      let legacy = Filename.concat home ".local/share/learningabook" in
      if Sys.file_exists legacy && Sys.file_exists (Filename.concat legacy "data.db")
      then legacy
      else if Sys.win32 then
        (match Sys.getenv_opt "LOCALAPPDATA" with
         | Some p -> Filename.concat p "LearningABook"
         | None -> legacy)
      else legacy

(** 查找 assets/fonts/ 下的内置字体（跨系统统一 UI 外观）
    返回绝对路径。搜索顺序：数据目录 fonts/ > 可执行文件向上搜索 > 当前目录 *)
let find_bundled_font () : string option =
  (* 从可执行文件/当前目录向上搜索 assets/fonts *)
  let rec find_assets_up start =
    let dir = if Sys.is_directory start then start else Filename.dirname start in
    let candidate = Filename.concat dir "assets/fonts" in
    if Sys.file_exists candidate && Sys.is_directory candidate then Some candidate
    else
      let parent = Filename.dirname dir in
      if parent = dir || parent = "" then None
      else find_assets_up parent
  in
  (* 首选：数据目录（安装时复制，绝对路径最可靠） *)
  let data_fonts_dir = Filename.concat (get_data_dir ()) "fonts" in
  let search_dirs =
    (if Sys.file_exists data_fonts_dir && Sys.is_directory data_fonts_dir
     then [data_fonts_dir] else [])
    @ (match find_assets_up Sys.executable_name with Some d -> [d] | None -> [])
    @ (match find_assets_up (Sys.getcwd ()) with Some d -> [d] | None -> [])
    @ ["assets/fonts"]
  in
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
            let font_files = List.filter is_font_file files in
            let font_files = List.sort (fun a b ->
              let sa = (try (Unix.stat (Filename.concat dir a)).Unix.st_size with _ -> 0) in
              let sb = (try (Unix.stat (Filename.concat dir b)).Unix.st_size with _ -> 0) in
              compare sa sb
            ) font_files in
            match font_files with
            | f :: _ -> Some (Filename.concat dir f)
            | [] -> try_dirs rest
          with Sys_error _ | Unix.Unix_error _ -> try_dirs rest
        else try_dirs rest
  in
  try_dirs search_dirs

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

let next_font_id = ref 0

let open_font ?(size = 18) path : font =
  init_ttf ();
  match Tsdl_ttf.Ttf.open_font path size with
  | Ok ttf ->
      incr next_font_id;
      { id = !next_font_id; ttf; size;
        line_skip = Tsdl_ttf.Ttf.font_line_skip ttf;
        height = Tsdl_ttf.Ttf.font_height ttf }
  | Error (`Msg msg) ->
      failwith (sprintf "Engine: cannot open font %s: %s" path msg)

(* ── CJK 字符宽度估算 ── *)

(** 每个字体缓存 CJK 字符的平均宽度 *)
let cjk_avg_cache : (font, int) Hashtbl.t = Hashtbl.create 4

(** 写入一个 Unicode 码点到 Buffer（UTF-8 编码） *)
let buf_add_utf8 (buf : Buffer.t) (cp : int) =
  if cp < 0x80 then
    Buffer.add_char buf (Char.chr cp)
  else if cp < 0x800 then begin
    Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end else begin
    Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end

(** 用一组常见 CJK 字符采样，估算该字体的 CJK 平均字宽 *)
let sample_cjk_avg (f : font) : int =
  match Hashtbl.find_opt cjk_avg_cache f with
  | Some w -> w
  | None ->
      (* 100 个最常见的 CJK 字符码点作为样本 *)
      let sample_cps = [
        0x7684;0x4E00;0x662F;0x5728;0x4E0D;0x4E86;0x6709;0x548C;0x4EBA;0x8FD9;
        0x4E2D;0x5927;0x4E3A;0x4E0A;0x4E2A;0x56FD;0x6211;0x4EE5;0x8981;0x4ED6;
        0x65F6;0x6765;0x7528;0x4EEC;0x751F;0x5230;0x4F5C;0x5730;0x4E8E;0x51FA;
        0x5C31;0x5206;0x5BF9;0x6210;0x4F1A;0x53EF;0x4E3B;0x53D1;0x5E74;0x52A8;
        0x540C;0x5DE5;0x4E5F;0x80FD;0x4E0B;0x8FC7;0x5B50;0x8BF4;0x4EA7;0x79CD;
        0x9762;0x800C;0x65B9;0x540E;0x591A;0x5B9A;0x884C;0x5B66;0x6CD5;0x6240;
        0x6C11;0x5F97;0x7ECF;0x5341;0x4E09;0x4E4B;0x8FDB;0x7740;0x7B49;0x90E8;
        0x5EA6;0x5BB6;0x7535;0x529B;0x91CC;0x5982;0x6C34;0x5316;0x9AD8;0x81EA;
        0x4E8C;0x7406;0x8D77;0x5C0F;0x7269;0x73B0;0x5B9E;0x52A0;0x91CF;0x90FD;
        0x4E24;0x4F53;0x5236;0x673A;0x5F53;0x4F7F;0x70B9;0x4ECE;0x4E1A;0x672C;
      ] in
      let buf = Buffer.create 512 in
      List.iter (buf_add_utf8 buf) sample_cps;
      let sample = Buffer.contents buf in
      let sample_w =
        match Tsdl_ttf.Ttf.size_utf8 f.ttf sample with
        | Ok (w, _) -> w
        | Error _ -> String.length sample * (f.size / 2)
      in
      let avg = sample_w / List.length sample_cps in
      Hashtbl.add cjk_avg_cache f avg;
      avg

(** 快速估算文本宽度：CJK 字符用平均值（跳过 SDL_ttf），ASCII 片段实测 *)
let estimate_width (f : font) (text : string) : int =
  let cjk_avg = sample_cjk_avg f in
  let cjk_char_count = ref 0 in
  let ascii_buf = Buffer.create 64 in
  let total = ref 0 in
  let len = String.length text in
  let i = ref 0 in
  let flush_ascii () =
    if Buffer.length ascii_buf > 0 then begin
      let s = Buffer.contents ascii_buf in
      let w = match Tsdl_ttf.Ttf.size_utf8 f.ttf s with
        | Ok (w, _) -> w | Error _ -> String.length s * (f.size / 2)
      in
      total := !total + w;
      Buffer.clear ascii_buf
    end
  in
  while !i < len do
    let b = Char.code (String.get text !i) in
    if b < 0x80 then begin
      (* ASCII 单字节 *)
      Buffer.add_char ascii_buf (String.get text !i);
      incr i
    end else begin
      (* 多字节 UTF-8 序列（极大概率是 CJK 字符） *)
      flush_ascii ();
      incr cjk_char_count;
      (* 跳过该字符的剩余 continuation bytes *)
      let skip = if b < 0xE0 then 1 else if b < 0xF0 then 2 else 3 in
      i := !i + 1 + skip
    end
  done;
  flush_ascii ();
  !total + !cjk_char_count * cjk_avg

(** 快速判断文本是否为 CJK 主导：
    不逐字解码 UTF-8，而是通过字节特征判断。
    CJK 文本的 UTF-8 编码中，几乎所有字节的高位都是 1（0x80-0xFF），
    而 ASCII 文本的字节都在 0x00-0x7F 范围。 *)
let is_cjk_heavy (text : string) : int * int =
  let cjk_bytes = ref 0 in
  let ascii_bytes = ref 0 in
  String.iter (fun c ->
    let b = Char.code c in
    if b >= 0x80 then incr cjk_bytes else incr ascii_bytes
  ) text;
  (!cjk_bytes, !ascii_bytes)

let measure_width (f : font) (text : string) : int =
  if text = "" then 0
  else if String.length text < 12 then
    (match Tsdl_ttf.Ttf.size_utf8 f.ttf text with
     | Ok (w, _) -> w
     | Error _ -> String.length text * (f.size / 2))
  else
    let cjk_bytes, ascii_bytes = is_cjk_heavy text in
    let total = cjk_bytes + ascii_bytes in
    if total > 0 && cjk_bytes * 4 >= total then
      (* >=80% 高位置位 → CJK 文本 → 估算 *)
      estimate_width f text
    else
      (match Tsdl_ttf.Ttf.size_utf8 f.ttf text with
       | Ok (w, _) -> w
       | Error _ -> String.length text * (f.size / 2))

(** UTF-8 字符个数 *)
let utf8_char_count (s : string) : int =
  let n = ref 0 in
  String.iter (fun c -> if Char.code c land 0xC0 <> 0x80 then incr n) s;
  !n

(** 解码从字节偏移 [i] 开始的 UTF-8 字符，返回 (码点, 字节长度)。 *)
let utf8_codepoint_at (s : string) (i : int) : int * int =
  let n = String.length s in
  let b0 = Char.code s.[i] in
  if b0 < 0x80 then (b0, 1)
  else if b0 land 0xE0 = 0xC0 && i + 1 < n then
    (((b0 land 0x1F) lsl 6) lor (Char.code s.[i + 1] land 0x3F), 2)
  else if b0 land 0xF0 = 0xE0 && i + 2 < n then
    (((b0 land 0x0F) lsl 12)
     lor ((Char.code s.[i + 1] land 0x3F) lsl 6)
     lor (Char.code s.[i + 2] land 0x3F), 3)
  else if b0 land 0xF8 = 0xF0 && i + 3 < n then
    (((b0 land 0x07) lsl 18)
     lor ((Char.code s.[i + 1] land 0x3F) lsl 12)
     lor ((Char.code s.[i + 2] land 0x3F) lsl 6)
     lor (Char.code s.[i + 3] land 0x3F), 4)
  else (b0, 1)

let is_space_codepoint cp =
  cp = 0x20 || cp = 0x09 || cp = 0x0A || cp = 0x0D || cp = 0x00A0
  || cp = 0x3000 || (cp >= 0x2000 && cp <= 0x200A)

(** 中日韩文字与全角/中文标点：这些字符按“字间距”拉开。 *)
let is_cjk_codepoint cp =
  (cp >= 0x2E80 && cp <= 0x9FFF)
  || (cp >= 0xF900 && cp <= 0xFAFF)
  || (cp >= 0xFE30 && cp <= 0xFE4F)
  || (cp >= 0xFF00 && cp <= 0xFFEF)
  || (cp >= 0x20000 && cp <= 0x2FA1F)

(** 字间距只作用于汉字/全角标点以及单词之间的空格；
    英文等拉丁文字母之间不额外加间距。 *)
let is_spacing_codepoint cp =
  is_space_codepoint cp || is_cjk_codepoint cp

let spacing_slot_count (s : string) : int =
  let n = String.length s in
  let i = ref 0 and count = ref 0 in
  while !i < n do
    let cp, len = utf8_codepoint_at s !i in
    if is_spacing_codepoint cp then incr count;
    i := !i + max 1 len
  done;
  !count

(** 带字间距（中文按字、英文按单词空格）的显示宽度 *)
let display_width (f : font) ~(char_spacing : int) (s : string) : int =
  measure_width f s + char_spacing * spacing_slot_count s

(* ── Line Layout ── *)

type line_part =
  | LText of string
  | LImage of string * int * int  (* 路径, 宽, 高 *)

type line = {
  text : string;
  width : int;
  height : int;
  start_off : int;  (* 行首在章节原文中的字节偏移 *)
  end_off : int;    (* 行尾之后在章节原文中的字节偏移 *)
  image : string option;  (* Some path 表示这是一张插图块 *)
  parts : line_part list; (* 非空时表示含行内字符图的一行，按 segments 绘制 *)
}
type page = { lines : line list; total_height : int }

(* 图片加载初始化与尺寸缓存（插图排版/绘制共用） *)
let image_init_done = ref false
let ensure_image_init () =
  if not !image_init_done then begin
    image_init_done := true;
    try
      let open Tsdl_image in
      ignore (Image.init Image.Init.(jpg + png + webp + tif))
    with _ -> ()
  end

let image_size_cache : (string, int * int) Hashtbl.t = Hashtbl.create 64

(** 直接读取 PNG IHDR 获取尺寸，避免为了量尺寸而整张解码图片；
    PDF 页面图片始终是 PNG，首次显示时还会再解码上传纹理，这里省掉一次解码 *)
let png_header_size (path : string) : (int * int) option =
  try
    let ic = open_in_bin path in
    Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
      let b = really_input_string ic 24 in
      if Char.code b.[0] = 137 && b.[1] = 'P' && b.[2] = 'N' && b.[3] = 'G'
         && Char.code b.[4] = 13 && Char.code b.[5] = 10
         && Char.code b.[6] = 26 && Char.code b.[7] = 10
      then begin
        let be32 off =
          (Char.code b.[off] lsl 24) lor (Char.code b.[off + 1] lsl 16)
          lor (Char.code b.[off + 2] lsl 8) lor Char.code b.[off + 3]
        in
        let w = be32 16 and h = be32 20 in
        if w > 0 && h > 0 then Some (w, h) else None
      end else None)
  with _ -> None

let load_image_size (path : string) : (int * int) option =
  match Hashtbl.find_opt image_size_cache path with
  | Some d -> Some d
  | None ->
      (match png_header_size path with
       | Some (w, h) as d ->
           Hashtbl.replace image_size_cache path (w, h);
           d
       | None ->
           ensure_image_init ();
           (try
              match Tsdl_image.Image.load path with
              | Ok surface ->
                  let w, h = Tsdl.Sdl.get_surface_size surface in
                  Tsdl.Sdl.free_surface surface;
                  if w > 0 && h > 0 then begin
                    Hashtbl.replace image_size_cache path (w, h);
                    Some (w, h)
                  end else None
              | Error _ -> None
            with _ -> None))

let layout_text ?(char_spacing = 0) ?(line_spacing = 0)
    ?(max_image_height = 100000)
    (f : font) ~(max_width : int) (text : string) : line list =
  let width s = display_width f ~char_spacing s in
  let line_h = max 1 (f.line_skip + line_spacing) in
  let lines = ref [] in
  let cur_buf = Buffer.create 256 in
  let cur_width = ref 0 in
  let cur_start = ref (-1) in
  let cur_end = ref 0 in
  let space_w = width " " in

  let flush () =
    if Buffer.length cur_buf > 0 then begin
      let s = Buffer.contents cur_buf in
      let start_off = if !cur_start >= 0 then !cur_start else !cur_end in
      lines := { text = s; width = width s; height = line_h;
                 start_off; end_off = !cur_end; image = None; parts = [] } :: !lines
    end;
    Buffer.clear cur_buf;
    cur_width := 0;
    cur_start := -1
  in

  (* 将一个 token 追加到当前行，必要时先换行。
     start_off/end_off 是该 token 在章节原文中的字节范围。 *)
  let add_token ~(start_off : int) ~(end_off : int) (token : string) =
    let w = width token in
    if !cur_width = 0 then begin
      cur_start := start_off;
      Buffer.add_string cur_buf token;
      cur_width := w;
      cur_end := end_off
    end else if !cur_width + space_w + w <= max_width then begin
      Buffer.add_char cur_buf ' ';
      Buffer.add_string cur_buf token;
      cur_width := !cur_width + space_w + w;
      cur_end := end_off
    end else begin
      flush ();
      cur_start := start_off;
      Buffer.add_string cur_buf token;
      cur_width := w;
      cur_end := end_off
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

  (* 对过长 token 折行：指数搜索 + 二分查找最大可放入前缀（UTF-8 安全）。
     start_off 是 token 在章节原文中的起始字节偏移。 *)
  let rec break_long (token : string) (start_off : int) =
    let len = String.length token in
    if width token <= max_width then
      add_token ~start_off ~end_off:(start_off + len) token
    else begin
      (* 指数搜索：找到第一个超出宽度的位置 *)
      let rec expo pos =
        if pos >= len then len
        else
          let prefix = String.sub token 0 pos in
          if width prefix <= max_width then
            expo (min (pos * 2) len)
          else
            pos
      in
      let over = expo 16 in  (* 16 字节起步，已过 CJK 估算阈值 *)
      (* 二分查找精确断点（UTF-8 安全） *)
      let rec bsearch lo hi =
        if hi - lo <= 3 then begin
          (* 线性扫描最后几个字符边界 *)
          let rec linear p best =
            if p > hi then best
            else
              let prefix = String.sub token 0 p in
              if width prefix <= max_width then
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
            if width prefix <= max_width then
              bsearch mid hi
            else
              bsearch lo mid
      in
      let break_at = bsearch 0 over in
      if break_at = 0 then begin
        flush ();
        break_long token start_off
      end else begin
        let prefix = String.sub token 0 break_at in
        add_token ~start_off ~end_off:(start_off + break_at) prefix;
        let rest = String.sub token break_at (len - break_at) in
        break_long rest (start_off + break_at)
      end
    end
  in

  (* 按段落（'\n'）和空格切分，同时保留每个 token 的源文本偏移 *)
  let process_inline_paragraph (pstart : int) (pend : int) =
    let inl_prefix = "\001IMGI:" in
    let inl_len = String.length inl_prefix in
    let line_parts = ref [] in
    let ltext = Buffer.create 64 in
    let lwidth = ref 0 in
    let lstart = ref pstart in
    let lend = ref pstart in
    let started = ref false in
    let flush_ltext () =
      if Buffer.length ltext > 0 then begin
        line_parts := LText (Buffer.contents ltext) :: !line_parts;
        Buffer.clear ltext
      end
    in
    let flush_line () =
      flush_ltext ();
      if !line_parts <> [] then begin
        let parts = List.rev !line_parts in
        let txt =
          parts
          |> List.filter_map (function LText t -> Some t | LImage _ -> None)
          |> String.concat ""
        in
        lines :=
          { text = txt; width = !lwidth; height = line_h;
            start_off = !lstart; end_off = !lend; image = None; parts }
          :: !lines;
        line_parts := [];
        lwidth := 0;
        started := false
      end
    in
    let i = ref pstart in
    while !i < pend do
      if !i + inl_len <= pend && String.sub text !i inl_len = inl_prefix then begin
        let j = ref (!i + inl_len) in
        while !j < pend && text.[!j] <> '\002' do incr j done;
        if !j < pend then begin
          let path = String.sub text (!i + inl_len) (!j - !i - inl_len) in
          (match load_image_size path with
           | Some (iw, ih) when iw > 0 && ih > 0 ->
               let target_h = max 4 (f.line_skip - 4) in
               let scale =
                 min (float target_h /. float ih)
                     (float max_width /. float iw)
               in
               let dw = max 1 (int_of_float (float iw *. scale +. 0.5)) in
               let dh = max 1 (int_of_float (float ih *. scale +. 0.5)) in
               if !lwidth > 0 && !lwidth + dw > max_width then flush_line ();
               if not !started then begin lstart := !i; started := true end;
               flush_ltext ();
               line_parts := LImage (path, dw, dh) :: !line_parts;
               lwidth := !lwidth + dw;
               lend := !j + 1
           | _ -> ());
          i := !j + 1
        end else i := pend
      end else begin
        let c = text.[!i] in
        if c = ' ' || c = '\t' then begin
          if !lwidth > 0 then begin
            if !lwidth + space_w > max_width then flush_line ()
            else begin
              if not !started then begin lstart := !i; started := true end;
              Buffer.add_char ltext ' ';
              lwidth := !lwidth + space_w;
              lend := !i + 1
            end
          end;
          incr i
        end else begin
          let next = next_utf8_pos text !i in
          let ch = String.sub text !i (next - !i) in
          let cw = width ch in
          if !lwidth > 0 && !lwidth + cw > max_width then flush_line ();
          if not !started then begin lstart := !i; started := true end;
          Buffer.add_string ltext ch;
          lwidth := !lwidth + cw;
          lend := next;
          i := next
        end
      end
    done;
    flush_line ()
  in
  let contains_inline_token (s : string) =
    let m = String.length "\001IMGI:" in
    let n = String.length s in
    let rec loop i =
      if i + m > n then false
      else if String.sub s i m = "\001IMGI:" then true
      else loop (i + 1)
    in
    loop 0
  in
  let process_paragraph (pstart : int) (pend : int) =
    let seg = String.sub text pstart (pend - pstart) in
    let trimmed = String.trim seg in
    let tlen = String.length trimmed in
    if tlen > 6 && String.sub trimmed 0 5 = "\x01IMG:"
       && trimmed.[tlen - 1] = '\x02'
    then begin
      let path = String.sub trimmed 5 (tlen - 6) in
      match load_image_size path with
      | Some (iw, ih) ->
          let scale =
            min 1.0
              (min (float max_width /. float iw)
                   (float (max 1 max_image_height) /. float ih))
          in
          let dw = max 1 (int_of_float (float iw *. scale +. 0.5)) in
          let dh = max 1 (int_of_float (float ih *. scale +. 0.5)) in
          lines :=
            { text = ""; width = dw; height = dh + 8;
              start_off = pstart; end_off = pend; image = Some path;
              parts = [] }
            :: !lines
      | None ->
          let ph = "[图片]" in
          lines :=
            { text = ph; width = width ph; height = line_h;
              start_off = pstart; end_off = pend; image = None; parts = [] }
            :: !lines
    end else if contains_inline_token seg then
      process_inline_paragraph pstart pend
    else begin
      let j = ref pstart in
      while !j < pend do
        while !j < pend && text.[!j] = ' ' do incr j done;
        let tok_start = !j in
        while !j < pend && text.[!j] <> ' ' do incr j done;
        if !j > tok_start then begin
          let token = String.sub text tok_start (!j - tok_start) in
          if width token > max_width then
            break_long token tok_start
          else
            add_token ~start_off:tok_start ~end_off:!j token
        end
      done;
      flush ()
    end
  in
  let n = String.length text in
  let pstart = ref 0 in
  let i = ref 0 in
  while !i <= n do
    if !i = n || text.[!i] = '\n' then begin
      process_paragraph !pstart !i;
      pstart := !i + 1
    end;
    incr i
  done;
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

(** 一页覆盖的章节原文字节范围 [start, end)。
    用于把阅读进度、笔记等锚定到与分页无关的字符偏移。 *)
let page_source_range (p : page) : int * int =
  match p.lines with
  | [] -> (0, 0)
  | first :: rest ->
      let last = List.fold_left (fun _ l -> l) first rest in
      (first.start_off, last.end_off)

(** UTF-8 字符边界辅助函数（供鼠标选区映射使用） *)
let utf8_next_pos (s : string) (pos : int) : int =
  if pos >= String.length s then pos
  else
    let c = Char.code (String.get s pos) in
    pos + (if c < 0x80 then 1
           else if c < 0xE0 then 2
           else if c < 0xF0 then 3
           else 4)

let clamp_utf8_boundary (s : string) (pos : int) : int =
  let n = String.length s in
  let rec back p =
    if p <= 0 then 0
    else if Char.code (String.get s p) land 0xC0 = 0x80 then back (p - 1)
    else p
  in
  if pos >= n then n else back (max 0 pos)

(** 把行内横坐标换算成行文本中的字节偏移（取最近的字符边界） *)
let char_offset_at_x ?(char_spacing = 0) (f : font) (l : line) (x : int) : int =
  let text = l.text in
  let n = String.length text in
  if x <= 0 || n = 0 then 0
  else
    let w_of s = display_width f ~char_spacing s in
    let rec loop pos =
      if pos >= n then n
      else
        let next = utf8_next_pos text pos in
        let w = w_of (String.sub text 0 next) in
        if x < w then begin
          let w0 = if pos = 0 then 0
                   else w_of (String.sub text 0 pos) in
          if x - w0 <= w - x then pos else next
        end else loop next
    in
    loop 0

(* ── Canvas Rendering ── *)

type text_annotation_style =
  | Mark_highlight     (* 半透明背景色块 *)
  | Mark_underline     (* 实线下划线 *)
  | Mark_strikethrough (* 删除线 *)
  | Mark_dotted        (* 点状下划线（笔记） *)

type text_annotation = {
  ta_start : int;
  ta_end : int;
  ta_rgb : int * int * int;
  ta_style : text_annotation_style;
}

type canvas = {
  widget : Bogue.Widget.t;
  area : Bogue.Sdl_area.t;
  mutable width : int;
  mutable height : int;
  mutable bg_color : int * int * int;
  (* 选区/闪烁范围：画在缓存页内容之上，拖动选区时只重绘这一层 *)
  mutable marks : (int * int * (int * int * int)) list;
  (* 高亮/笔记标注也放在缓存之上的叠加层，增删/改色/改样式时无需整页重绘 *)
  mutable underlines : text_annotation list;
}

let create_canvas ~(width : int) ~(height : int) () : canvas =
  let bg = Bogue.Style.of_bg (Bogue.Style.opaque_bg (255, 255, 255)) in
  let w = Bogue.Widget.sdl_area ~w:width ~h:height ~style:bg () in
  let area = Bogue.Widget.get_sdl_area w in
  { widget = w; area; width; height; bg_color = (255, 255, 255);
    marks = []; underlines = [] }

let set_canvas_bg (c : canvas) (r : int) (g : int) (b : int) =
  c.bg_color <- (r, g, b)

(** 销毁并重建 canvas，清空旧纹理确保重建正确尺寸 *)
let resize_canvas ~(width : int) ~(height : int) () : canvas =
  let c = create_canvas ~width ~height () in
  Bogue.Sdl_area.clear c.area;
  c

(* 字符间距 > 0 时逐字符绘制：缓存每个字符的纹理，避免每次重绘都重新
   光栅化并上传纹理。 *)
let glyph_cache : (int * string * int * int * int,
                   Tsdl.Sdl.texture * int * int) Hashtbl.t = Hashtbl.create 4096
let glyph_cache_renderer : Tsdl.Sdl.renderer option ref = ref None

(* 文本行纹理缓存：切换标签/回到已读页时避免重复 SDL_ttf 光栅化整页文字 *)
let line_texture_cache :
    (int * int * int * int * int * string,
     Tsdl.Sdl.texture * int * int) Hashtbl.t = Hashtbl.create 256
let line_texture_order :
    (int * int * int * int * int * string) list ref = ref []
let line_texture_renderer : Tsdl.Sdl.renderer option ref = ref None
let line_texture_max = 768

let ensure_line_texture_renderer (renderer : Tsdl.Sdl.renderer) : unit =
  match !line_texture_renderer with
  | Some r when r == renderer -> ()
  | _ ->
      Hashtbl.iter (fun _ (tex, _, _) ->
          (try Tsdl.Sdl.destroy_texture tex with _ -> ())
        ) line_texture_cache;
      Hashtbl.clear line_texture_cache;
      line_texture_order := [];
      line_texture_renderer := Some renderer

let get_line_texture (renderer : Tsdl.Sdl.renderer) (f : font)
    (color : Tsdl.Sdl.color) (text : string)
    : (Tsdl.Sdl.texture * int * int) option =
  ensure_line_texture_renderer renderer;
  let cr = Tsdl.Sdl.Color.r color and cg = Tsdl.Sdl.Color.g color
  and cb = Tsdl.Sdl.Color.b color and ca = Tsdl.Sdl.Color.a color in
  let key = (f.id, cr, cg, cb, ca, text) in
  match Hashtbl.find_opt line_texture_cache key with
  | Some entry ->
      line_texture_order :=
        key :: List.filter (fun k -> k <> key) !line_texture_order;
      Some entry
  | None ->
      (match Tsdl_ttf.Ttf.render_utf8_blended f.ttf text color with
       | Ok surface ->
           (match Tsdl.Sdl.create_texture_from_surface renderer surface with
            | Ok tex ->
                Tsdl.Sdl.free_surface surface;
                (match Tsdl.Sdl.query_texture tex with
                 | Ok (_, _, (tw, th)) ->
                     (try
                        ignore (Tsdl.Sdl.set_texture_blend_mode tex
                                  Tsdl.Sdl.Blend.mode_blend)
                      with _ -> ());
                     Hashtbl.replace line_texture_cache key (tex, tw, th);
                     line_texture_order :=
                       key :: List.filter (fun k -> k <> key) !line_texture_order;
                     let rec trim order =
                       if List.length order > line_texture_max then
                         match List.rev order with
                         | oldest :: rest_rev ->
                             (match Hashtbl.find_opt line_texture_cache oldest with
                              | Some (old_tex, _, _) ->
                                  (try Tsdl.Sdl.destroy_texture old_tex with _ -> ())
                              | None -> ());
                             Hashtbl.remove line_texture_cache oldest;
                             trim (List.rev rest_rev)
                         | [] -> []
                       else order
                     in
                     line_texture_order := trim !line_texture_order;
                     Some (tex, tw, th)
                 | Error _ ->
                     Tsdl.Sdl.destroy_texture tex;
                     None)
            | Error _ ->
                Tsdl.Sdl.free_surface surface;
                None)
       | Error (`Msg e) ->
           eprintf "[Engine] render fail: %s\n%!" e;
           None)

let render_page ?(y0 = 0) ?(x0 = 10) ?(char_spacing = 0)
    ?(marks : (int * int * (int * int * int)) list = [])
    ?(underlines : text_annotation list = [])
    ?(cover_image : string option = None)
    (c : canvas) (f : font) (page : page) (color : Tsdl.Sdl.color) : unit =
  let t0 = Unix.gettimeofday () in
  let (br, bg, bb) = c.bg_color in
  Bogue.Sdl_area.clear c.area;
  let margin = x0 in
  let text_w s = display_width f ~char_spacing s in
  (* 封面页：把封面图片等比缩放后居中绘制 *)
  let draw_cover renderer =
    match cover_image with
    | Some path ->
        (try
           ensure_image_init ();
           match Tsdl_image.Image.load path with
           | Ok surface ->
               let sw, sh = Tsdl.Sdl.get_surface_size surface in
               (match Tsdl.Sdl.create_texture_from_surface renderer surface with
                | Ok tex ->
                    let avail_w = max 10 (c.width - 2 * margin) in
                    let avail_h = max 10 (c.height - 2 * y0) in
                    let scale =
                      min (float avail_w /. float (max 1 sw))
                          (float avail_h /. float (max 1 sh))
                    in
                    let dw = max 1 (int_of_float (float sw *. scale +. 0.5)) in
                    let dh = max 1 (int_of_float (float sh *. scale +. 0.5)) in
                    let dx = margin + (avail_w - dw) / 2 in
                    let dy = y0 + (avail_h - dh) / 2 in
                    let dst = Tsdl.Sdl.Rect.create ~x:dx ~y:dy ~w:dw ~h:dh in
                    ignore (Tsdl.Sdl.render_copy renderer tex ~dst);
                    Tsdl.Sdl.destroy_texture tex
                | Error _ -> ());
               Tsdl.Sdl.free_surface surface
           | Error (`Msg e) ->
               eprintf "[Engine] cover image load failed (%s): %s\n%!" path e
        with e ->
          eprintf "[Engine] cover image error (%s): %s\n%!"
            path (Printexc.to_string e))
    | None -> ()
  in
  let y = ref y0 in
  let geoms =
    List.map (fun (l : line) ->
      let line_y = !y in
      y := !y + l.height;
      let (vtext, vmap) =
        if l.parts = [] && Locale.has_rtl_text l.text then begin
          let cps = Locale.rtl_utf8_decode l.text in
          let base_rtl = Locale.rtl_first_strong_rtl cps in
          let (vtext, map) =
            Locale.rtl_visualize_with_map ~base_rtl l.text
          in
          (vtext, Some map)
        end else (l.text, None)
      in
      (l, line_y, vtext, vmap)) page.lines
  in
  (* Map a logical byte offset in the source line to an x coordinate using the
     visual text and the logical->visual byte mapping for RTL lines. *)
  let line_x_of_offset (l : line) (vtext : string) (vmap : int array option)
      (off : int) : int =
    match vmap with
    | None -> margin + text_w (String.sub l.text 0 off)
    | Some map ->
        let voff =
          if off < 0 then 0
          else if off < Array.length map then map.(off)
          else String.length vtext
        in
        let voff = max 0 (min (String.length vtext) voff) in
        margin + text_w (String.sub vtext 0 voff)
  in
  (* 选区/闪烁范围显示在文字上方（见下方缓存后的 marks 图层） *)
  let draw_marks renderer (marks : (int * int * (int * int * int)) list) =
    if marks <> [] then begin
      let light_bg = br + bg + bb > 380 in
      if light_bg then
        ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer Tsdl.Sdl.Blend.mode_mod)
      else
        ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer Tsdl.Sdl.Blend.mode_blend);
      List.iter (fun (start_off, end_off, (cr, cg, cb)) ->
        List.iter (fun (l, line_y, vtext, vmap) ->
          let a = max start_off l.start_off in
          let b = min end_off l.end_off in
          if b > a then begin
            let la = clamp_utf8_boundary l.text (a - l.start_off) in
            let lb = clamp_utf8_boundary l.text (b - l.start_off) in
            if lb > la then begin
              let xa0 = line_x_of_offset l vtext vmap la in
              let xb0 = line_x_of_offset l vtext vmap lb in
              let x_a = min xa0 xb0 and x_b = max xa0 xb0 in
              if x_b > x_a then begin
                let alpha = if light_bg then 255 else 90 in
                ignore (Tsdl.Sdl.set_render_draw_color renderer cr cg cb alpha);
                let rect = Tsdl.Sdl.Rect.create ~x:x_a ~y:line_y
                    ~w:(x_b - x_a) ~h:(max 1 (min l.height f.line_skip - 1)) in
                ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect))
              end
            end
          end
        ) geoms
      ) marks;
      ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer Tsdl.Sdl.Blend.mode_blend)
    end
  in
  let draw_text renderer x y text =
    match get_line_texture renderer f color text with
    | Some (tex, tw, th) ->
        let dst = Tsdl.Sdl.Rect.create ~x ~y ~w:tw ~h:th in
        ignore (Tsdl.Sdl.render_copy renderer tex ~dst)
    | None -> ()
  in
  let draw_glyph renderer x y sub =
    (match !glyph_cache_renderer with
     | Some r when r == renderer -> ()
     | _ ->
         Hashtbl.clear glyph_cache;
         glyph_cache_renderer := Some renderer);
    let cr = Tsdl.Sdl.Color.r color and cg = Tsdl.Sdl.Color.g color
    and cb = Tsdl.Sdl.Color.b color in
    let key = (f.id, sub, cr, cg, cb) in
    let entry =
      match Hashtbl.find_opt glyph_cache key with
      | Some e -> Some e
      | None ->
          (match Tsdl_ttf.Ttf.render_utf8_blended f.ttf sub color with
           | Ok surface ->
               (match Tsdl.Sdl.create_texture_from_surface renderer surface with
                | Ok tex ->
                    let dims =
                      match Tsdl.Sdl.query_texture tex with
                      | Ok (_, _, (tw, th)) -> Some (tw, th)
                      | Error _ -> None
                    in
                    Tsdl.Sdl.free_surface surface;
                    (match dims with
                     | Some (tw, th) ->
                         let e = (tex, tw, th) in
                         Hashtbl.replace glyph_cache key e;
                         Some e
                     | None ->
                         Tsdl.Sdl.destroy_texture tex;
                         None)
                | Error _ ->
                    Tsdl.Sdl.free_surface surface;
                    None)
           | Error (`Msg e) ->
               eprintf "[Engine] render fail: %s
%!" e;
               None)
    in
    match entry with
    | Some (tex, tw, th) ->
        let dst = Tsdl.Sdl.Rect.create ~x ~y ~w:tw ~h:th in
        ignore (Tsdl.Sdl.render_copy renderer tex ~dst)
    | None -> ()
  in
  (* 带字间距绘制：拉丁单词整体绘制（保持字形间距），
     仅在中文/全角字符之后和空格之后追加 char_spacing。 *)
  let draw_text_spaced renderer x y text =
    if char_spacing <= 0 || text = "" then draw_text renderer x y text
    else begin
      let n = String.length text in
      let i = ref 0 in
      let cx = ref x in
      while !i < n do
        let start = !i in
        let ends_spacing = ref false in
        let keep_going = ref true in
        while !i < n && !keep_going do
          let cp, len = utf8_codepoint_at text !i in
          i := !i + max 1 len;
          if is_spacing_codepoint cp then begin
            ends_spacing := true;
            keep_going := false
          end
        done;
        let chunk = String.sub text start (!i - start) in
        draw_glyph renderer !cx y chunk;
        cx := !cx + measure_width f chunk
              + (if !ends_spacing then char_spacing else 0)
      done
    end
  in
  (* 背景、封面与正文全部放进同一个 SdlArea 绘制元素执行，
     避免 Bogue 50ms 超时把一次翻页重绘拆成两帧造成页面闪一下 *)
  let draw_page_content renderer =
    ignore (Tsdl.Sdl.set_render_draw_color renderer br bg bb 255);
    ignore (Tsdl.Sdl.render_clear renderer);
    draw_cover renderer;
    List.iter (fun (l, line_y, vtext, _vmap) ->
      match l.image with
      | Some path ->
          (* 插图块：按排版缩放后的宽高居中绘制 *)
          (try
             ensure_image_init ();
             match Tsdl_image.Image.load path with
             | Ok surface ->
                 let sw, sh = Tsdl.Sdl.get_surface_size surface in
                 (match Tsdl.Sdl.create_texture_from_surface renderer surface with
                  | Ok tex ->
                      let img_w = max 1 (min l.width sw) in
                      let img_h = max 1 (min (max 1 (l.height - 8)) sh) in
                      let avail_w = max 1 (c.width - 2 * margin) in
                      let dx = margin + max 0 ((avail_w - img_w) / 2) in
                      let dy = line_y + 4 in
                      let dst =
                        Tsdl.Sdl.Rect.create ~x:dx ~y:dy ~w:img_w ~h:img_h
                      in
                      ignore (Tsdl.Sdl.render_copy renderer tex ~dst);
                      Tsdl.Sdl.destroy_texture tex
                  | Error _ -> ());
                 Tsdl.Sdl.free_surface surface
             | Error _ -> ()
           with _ -> ())
      | None ->
          if l.parts <> [] then begin
            (* 含行内字符图片的一行：文字与图片按 parts 顺序排列绘制 *)
            let cx = ref margin in
            List.iter (function
              | LText s ->
                  draw_text_spaced renderer !cx line_y s;
                  cx := !cx + text_w s
              | LImage (path, iw, ih) ->
                  (try
                     ensure_image_init ();
                     match Tsdl_image.Image.load path with
                     | Ok surface ->
                         (match Tsdl.Sdl.create_texture_from_surface renderer surface with
                          | Ok tex ->
                              let iy = line_y + max 0 ((f.line_skip - ih) / 2) in
                              let dst =
                                Tsdl.Sdl.Rect.create ~x:!cx ~y:iy ~w:iw ~h:ih
                              in
                              ignore (Tsdl.Sdl.render_copy renderer tex ~dst);
                              Tsdl.Sdl.destroy_texture tex
                          | Error _ -> ());
                         Tsdl.Sdl.free_surface surface
                     | Error _ -> ()
                   with _ -> ());
                  cx := !cx + iw
            ) l.parts
          end else
            draw_text_spaced renderer margin line_y vtext
    ) geoms
  in
  Bogue.Sdl_area.add c.area ~name:"page_content" draw_page_content;
  (* 把背景和正文缓存成静态纹理；下划线、选区/闪烁放在缓存之后的叠加层，
     增删笔记或拖动选区时只更新叠加层，不再重新排版和重绘整页文字。 *)
  c.underlines <- underlines;
  c.marks <- marks;
  Bogue.Sdl_area.cache c.area;
  Bogue.Sdl_area.add c.area ~name:"overlays" (fun renderer ->
    let light_bg = br + bg + bb > 380 in
    let iter_annotation (ann : text_annotation)
        (f : line -> int -> int -> int -> unit) =
      List.iter (fun (l, line_y, vtext, vmap) ->
        let a = max ann.ta_start l.start_off in
        let b = min ann.ta_end l.end_off in
        if b > a then begin
          let la = clamp_utf8_boundary l.text (a - l.start_off) in
          let lb = clamp_utf8_boundary l.text (b - l.start_off) in
          if lb > la then begin
            let xa0 = line_x_of_offset l vtext vmap la in
            let xb0 = line_x_of_offset l vtext vmap lb in
            let x_a = min xa0 xb0 and x_b = max xa0 xb0 in
            if x_b > x_a then f l line_y x_a x_b
          end
        end
      ) geoms
    in
    (* 1. 高亮背景：浅色主题用正片叠底保留黑色文字，暗色主题用半透明叠加 *)
    if List.exists (fun (a : text_annotation) ->
         a.ta_style = Mark_highlight) c.underlines then begin
      if light_bg then
        ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                  Tsdl.Sdl.Blend.mode_mod)
      else
        ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                  Tsdl.Sdl.Blend.mode_blend);
      List.iter (fun (ann : text_annotation) ->
        if ann.ta_style = Mark_highlight then begin
          let (cr, cg, cb) = ann.ta_rgb in
          let alpha = if light_bg then 255 else 95 in
          iter_annotation ann (fun l line_y x_a x_b ->
            ignore (Tsdl.Sdl.set_render_draw_color renderer cr cg cb alpha);
            let rect = Tsdl.Sdl.Rect.create ~x:x_a ~y:line_y
                ~w:(x_b - x_a)
                ~h:(max 1 (min l.height f.line_skip - 1)) in
            ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect)))
        end
      ) c.underlines
    end;
    (* 2. 下划线 / 删除线 / 点状笔记下划线 *)
    ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer Tsdl.Sdl.Blend.mode_none);
    List.iter (fun (ann : text_annotation) ->
      if ann.ta_style <> Mark_highlight then begin
        let (cr0, cg0, cb0) = ann.ta_rgb in
        let (cr, cg, cb) =
          if light_bg && ann.ta_style <> Mark_dotted then
            (int_of_float (float cr0 *. 0.72 +. 0.5),
             int_of_float (float cg0 *. 0.72 +. 0.5),
             int_of_float (float cb0 *. 0.72 +. 0.5))
          else (cr0, cg0, cb0)
        in
        ignore (Tsdl.Sdl.set_render_draw_color renderer cr cg cb 255);
        iter_annotation ann (fun _l line_y x_a x_b ->
          match ann.ta_style with
          | Mark_underline ->
              let yline = line_y + max 1 (f.line_skip - 2) in
              let rect = Tsdl.Sdl.Rect.create ~x:x_a ~y:yline
                  ~w:(x_b - x_a) ~h:2 in
              ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect))
          | Mark_strikethrough ->
              let yline = line_y + max 1 (f.line_skip / 2 - 1) in
              let rect = Tsdl.Sdl.Rect.create ~x:x_a ~y:yline
                  ~w:(x_b - x_a) ~h:2 in
              ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect))
          | Mark_dotted ->
              let yline = line_y + max 1 (f.line_skip - 2) in
              let px = ref x_a in
              while !px < x_b do
                let w = min 2 (x_b - !px) in
                let rect = Tsdl.Sdl.Rect.create ~x:!px ~y:yline ~w ~h:1 in
                ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect));
                px := !px + 4
              done
          | Mark_highlight -> ())
      end
    ) c.underlines;
    draw_marks renderer c.marks);
  Bogue.Sdl_area.update c.area;
  (* Sdl_area.update 只把绘制表标记为待执行，不会请求窗口重绘；
     必须再调用 Widget.update 才会把窗口标脏，下一次 flip 才会显示新内容。 *)
  Bogue.Widget.update c.widget;
  let t1 = Unix.gettimeofday () in
  if t1 -. t0 > 0.03 then
    eprintf "[Engine] render_page: %.3fs lines:%d\n%!" (t1 -. t0) (List.length page.lines)

(** ── 固定版式页面渲染（PDF / CBZ 等） ──

    固定版式文档由 Reader 插件按需渲染为图片文件，GUI 只负责把当前页图片
    按适配模式绘制到阅读画布上。 *)

type page_fit =
  | Fit_page    (* 整页适配画布（旋转后的页面），居中显示 *)
  | Fit_width   (* 按画布宽度适配（旋转后的页面），顶部对齐 *)
  | Fit_actual  (* 原始图片像素 1:1 显示 *)
  | Fit_zoom of float  (* 相对“适合页面”的缩放倍数，1.0 = 适合页面 *)

type fixed_render_rect = {
  fx_x : float;
  fx_y : float;
  fx_w : float;
  fx_h : float;
  fx_rotation : int;       (* 0 / 90 / 180 / 270，顺时针 *)
  fx_scale : float;        (* 当前图片像素到画布像素的缩放系数 *)
  fx_base_scale : float;   (* 适合页面时的基础缩放系数 *)
}

type fixed_overlay_style =
  | Fo_fill            (* 半透明色块（选区/笔记/背景高亮） *)
  | Fo_underline       (* 实线下划线 *)
  | Fo_strikethrough   (* 删除线 *)
  | Fo_region          (* 区域批注：半透明填充 + 实线边框 *)

type fixed_overlay = {
  fo_x0 : float;   (* 归一化页面坐标 [0,1]，未旋转页面左上原点 *)
  fo_y0 : float;
  fo_x1 : float;
  fo_y1 : float;
  fo_color : int * int * int * int;  (* RGBA *)
  fo_style : fixed_overlay_style;
}

(** 固定版式图形标注（手写笔迹 / 箭头 / 矩形 / 图章），坐标均为未旋转页面归一化坐标 *)
type fixed_drawing_kind =
  | Fd_ink of (float * float) list
  | Fd_rect of float * float * float * float
  | Fd_arrow of float * float * float * float
  | Fd_stamp of float * float * string * float

type fixed_drawing = {
  fd_kind : fixed_drawing_kind;
  fd_color : int * int * int * int;
  fd_width : float;  (* 线宽：页面短边归一化比例 *)
}

(* 将未旋转页面归一化坐标按顺时针旋转角转换到旋转后页面坐标 *)
let rotate_normalized_rect (rotation : int) (x0, y0, x1, y1) =
  match ((rotation mod 360) + 360) mod 360 with
  | 90 -> (1.0 -. y1, x0, 1.0 -. y0, x1)
  | 180 -> (1.0 -. x1, 1.0 -. y1, 1.0 -. x0, 1.0 -. y0)
  | 270 -> (y0, 1.0 -. x1, y1, 1.0 -. x0)
  | _ -> (x0, y0, x1, y1)

let rotate_normalized_point (rotation : int) (x, y) =
  match ((rotation mod 360) + 360) mod 360 with
  | 90 -> (1.0 -. y, x)
  | 180 -> (1.0 -. x, 1.0 -. y)
  | 270 -> (y, 1.0 -. x)
  | _ -> (x, y)

let stamp_font_cache : (int, Tsdl_ttf.Ttf.font) Hashtbl.t = Hashtbl.create 8

let get_stamp_font (px : int) : Tsdl_ttf.Ttf.font option =
  let px = max 10 (min 240 px) in
  match Hashtbl.find_opt stamp_font_cache px with
  | Some f -> Some f
  | None ->
      (try
         init_ttf ();
         match Tsdl_ttf.Ttf.open_font default_font_path px with
         | Ok f ->
             Hashtbl.add stamp_font_cache px f;
             Some f
         | Error _ -> None
       with _ -> None)

let draw_thick_segment (renderer : Tsdl.Sdl.renderer)
    ~(color : Tsdl.Sdl.color) ~(thickness : float)
    (x0 : float) (y0 : float) (x1 : float) (y1 : float) : unit =
  let dx = x1 -. x0 and dy = y1 -. y0 in
  let len = sqrt (dx *. dx +. dy *. dy) in
  if len < 0.01 then ()
  else begin
    let half = max 0.5 (thickness /. 2.0) in
    let nx = -. dy /. len *. half and ny = dx /. len *. half in
    let fp x y = Tsdl.Sdl.Fpoint.create ~x ~y in
    let tex = fp 0.0 0.0 in
    let v x y = Tsdl.Sdl.Vertex.create ~position:(fp x y) ~color ~tex_coord:tex in
    let verts =
      [ v (x0 +. nx) (y0 +. ny);
        v (x1 +. nx) (y1 +. ny);
        v (x1 -. nx) (y1 -. ny);
        v (x0 -. nx) (y0 -. ny) ]
    in
    ignore (Tsdl.Sdl.render_geometry ~indices:[0; 1; 2; 0; 2; 3] renderer verts)
  end

let draw_disc (renderer : Tsdl.Sdl.renderer) ~(color : Tsdl.Sdl.color)
    ~(radius : float) (cx : float) (cy : float) : unit =
  let r = max 0.6 radius in
  let seg = 14 in
  let fp x y = Tsdl.Sdl.Fpoint.create ~x ~y in
  let tex = fp 0.0 0.0 in
  let v x y = Tsdl.Sdl.Vertex.create ~position:(fp x y) ~color ~tex_coord:tex in
  let center = v cx cy in
  let ring =
    List.init seg (fun i ->
        let a = 2.0 *. Float.pi *. float i /. float seg in
        v (cx +. r *. cos a) (cy +. r *. sin a))
  in
  let verts = center :: ring in
  let indices =
    List.concat (List.init seg (fun i ->
        [0; 1 + i; 1 + ((i + 1) mod seg)]))
  in
  ignore (Tsdl.Sdl.render_geometry ~indices renderer verts)

let draw_stamp_text (renderer : Tsdl.Sdl.renderer) ~(color : Tsdl.Sdl.color)
    ~(px : int) ~(cx : float) ~(cy : float) (text : string) : unit =
  match get_stamp_font px with
  | None -> ()
  | Some font ->
      let (tw, th) =
        try match Tsdl_ttf.Ttf.size_utf8 font text with
          | Ok d -> d
          | Error _ -> (px * max 1 (String.length text), px)
        with _ -> (px * max 1 (String.length text), px)
      in
      let pad_x = 8.0 and pad_y = 5.0 in
      let bx = cx -. float tw /. 2.0 -. pad_x in
      let by = cy -. float th /. 2.0 -. pad_y in
      let bw = float tw +. pad_x *. 2.0 and bh = float th +. pad_y *. 2.0 in
      let frame_col =
        Tsdl.Sdl.Color.create ~r:(Tsdl.Sdl.Color.r color)
          ~g:(Tsdl.Sdl.Color.g color) ~b:(Tsdl.Sdl.Color.b color)
          ~a:(min 255 (max 120 (Tsdl.Sdl.Color.a color / 2)))
      in
      let frame_th = max 1.5 (float px *. 0.07) in
      draw_thick_segment renderer ~color:frame_col ~thickness:frame_th
        bx by (bx +. bw) by;
      draw_thick_segment renderer ~color:frame_col ~thickness:frame_th
        (bx +. bw) by (bx +. bw) (by +. bh);
      draw_thick_segment renderer ~color:frame_col ~thickness:frame_th
        (bx +. bw) (by +. bh) bx (by +. bh);
      draw_thick_segment renderer ~color:frame_col ~thickness:frame_th
        bx (by +. bh) bx by;
      (try
         match Tsdl_ttf.Ttf.render_utf8_blended font text color with
         | Ok surface ->
             let sw, sh = Tsdl.Sdl.get_surface_size surface in
             (match Tsdl.Sdl.create_texture_from_surface renderer surface with
              | Ok tex ->
                  let dst =
                    Tsdl.Sdl.Rect.create
                      ~x:(int_of_float (cx -. float sw /. 2.0 +. 0.5))
                      ~y:(int_of_float (cy -. float sh /. 2.0 +. 0.5))
                      ~w:sw ~h:sh
                  in
                  ignore (Tsdl.Sdl.render_copy renderer tex ~dst);
                  Tsdl.Sdl.destroy_texture tex
              | Error _ -> ());
             Tsdl.Sdl.free_surface surface
         | Error _ -> ()
       with _ -> ())

(** 将归一化图形标注绘制到旋转后的页面显示矩形中 *)
let draw_fixed_drawing (renderer : Tsdl.Sdl.renderer) ~(x0 : float) ~(y0 : float)
    ~(w : float) ~(h : float) ~(rotation : int) (d : fixed_drawing) : unit =
  let w = max 1.0 w and h = max 1.0 h in
  let (r, g, b, a) = d.fd_color in
  let color = Tsdl.Sdl.Color.create ~r ~g ~b ~a in
  let map x y =
    let rx, ry = rotate_normalized_point rotation (x, y) in
    (x0 +. rx *. w, y0 +. ry *. h)
  in
  let thickness =
    max 2.0 (d.fd_width *. float (min (int_of_float (w +. 0.5)) (int_of_float (h +. 0.5))))
  in
  match d.fd_kind with
  | Fd_ink points ->
      let pts = List.map (fun (x, y) -> map x y) points in
      (match pts with
       | [] -> ()
       | [ (px, py) ] -> draw_disc renderer ~color ~radius:(max 1.0 (thickness /. 2.0)) px py
       | (sx, sy) :: rest ->
           draw_disc renderer ~color ~radius:(max 1.0 (thickness /. 2.0)) sx sy;
           let rec loop ax ay = function
             | [] -> ()
             | (bx, by) :: tl ->
                 draw_thick_segment renderer ~color ~thickness ax ay bx by;
                 loop bx by tl
           in
           loop sx sy rest;
           (match List.rev rest with
            | (ex, ey) :: _ ->
                draw_disc renderer ~color ~radius:(max 1.0 (thickness /. 2.0)) ex ey
            | [] -> ()))
  | Fd_rect (xa, ya, xb, yb) ->
      let px0, py0 = map xa ya in
      let px1, py1 = map xb yb in
      draw_thick_segment renderer ~color ~thickness px0 py0 px1 py0;
      draw_thick_segment renderer ~color ~thickness px1 py0 px1 py1;
      draw_thick_segment renderer ~color ~thickness px1 py1 px0 py1;
      draw_thick_segment renderer ~color ~thickness px0 py1 px0 py0
  | Fd_arrow (xa, ya, xb, yb) ->
      let px0, py0 = map xa ya in
      let px1, py1 = map xb yb in
      draw_thick_segment renderer ~color ~thickness px0 py0 px1 py1;
      let dx = px1 -. px0 and dy = py1 -. py0 in
      let len = sqrt (dx *. dx +. dy *. dy) in
      if len > 1.0 then begin
        let ang = atan2 dy dx in
        let head = max 8.0 (thickness *. 3.5) in
        let spread = 0.55 in
        let hx1 = px1 -. head *. cos (ang -. spread) in
        let hy1 = py1 -. head *. sin (ang -. spread) in
        let hx2 = px1 -. head *. cos (ang +. spread) in
        let hy2 = py1 -. head *. sin (ang +. spread) in
        draw_thick_segment renderer ~color ~thickness px1 py1 hx1 hy1;
        draw_thick_segment renderer ~color ~thickness px1 py1 hx2 hy2
      end
  | Fd_stamp (cx, cy, text, size) ->
      let px, py = map cx cy in
      let font_px =
        max 12 (int_of_float (size *. float (min (int_of_float (w +. 0.5))
                                               (int_of_float (h +. 0.5))) +. 0.5))
      in
      draw_stamp_text renderer ~color:(Tsdl.Sdl.Color.create ~r ~g ~b
                                        ~a:(max 190 a)) ~px:font_px ~cx:px ~cy:py text

(* 在固定页画布坐标中绘制一条叠加元素；下划线/删除线取文字矩形底边/中线 *)
let draw_fixed_overlay (renderer : Tsdl.Sdl.renderer) ~x0 ~y0 ~x1 ~y1
    (o : fixed_overlay) : unit =
  let w = max 1 (x1 - x0) and h = max 1 (y1 - y0) in
  let (cr, cg, cb, ca) = o.fo_color in
  let fill r g b a x y rw rh =
    ignore (Tsdl.Sdl.set_render_draw_color renderer r g b a);
    let rect = Tsdl.Sdl.Rect.create ~x ~y ~w:rw ~h:rh in
    ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect))
  in
  match o.fo_style with
  | Fo_region ->
      let fa = max 18 (min 110 (ca / 3)) in
      fill cr cg cb fa x0 y0 w h;
      let th = max 2 (min 3 (min w h / 30)) in
      fill cr cg cb ca x0 y0 w th;
      fill cr cg cb ca x0 (y1 - th) w th;
      fill cr cg cb ca x0 y0 th h;
      fill cr cg cb ca (x1 - th) y0 th h
  | Fo_fill ->
      fill cr cg cb ca x0 y0 w h
  | Fo_underline ->
      let th = min 2 h in
      fill cr cg cb ca x0 (y1 - th) w th
  | Fo_strikethrough ->
      let th = min 2 h in
      fill cr cg cb ca x0 (y0 + (h - th) / 2) w th

(* 连续滚动页面纹理缓存：滚轮滚动时避免重复解码 PNG 与重建纹理；
   限制缓存数量以控制显存/内存占用，渲染器变化时自动失效 *)
let fixed_texture_cache :
    (string, Tsdl.Sdl.texture * int * int) Hashtbl.t = Hashtbl.create 16
let fixed_texture_order : string list ref = ref []
let fixed_texture_renderer : Tsdl.Sdl.renderer option ref = ref None
let fixed_texture_max = 4

let ensure_fixed_texture_renderer (renderer : Tsdl.Sdl.renderer) : unit =
  match !fixed_texture_renderer with
  | Some r when r == renderer -> ()
  | _ ->
      Hashtbl.clear fixed_texture_cache;
      fixed_texture_order := [];
      fixed_texture_renderer := Some renderer

let touch_fixed_texture (path : string) : unit =
  fixed_texture_order :=
    path :: List.filter (fun k -> k <> path) !fixed_texture_order

let evict_fixed_textures () : unit =
  let rec trim order =
    if List.length order > fixed_texture_max then
      match List.rev order with
      | oldest :: rest_rev ->
          (match Hashtbl.find_opt fixed_texture_cache oldest with
           | Some (tex, _, _) ->
               (try Tsdl.Sdl.destroy_texture tex with _ -> ())
           | None -> ());
          Hashtbl.remove fixed_texture_cache oldest;
          trim (List.rev rest_rev)
      | [] -> []
    else order
  in
  fixed_texture_order := trim !fixed_texture_order

let get_fixed_texture (renderer : Tsdl.Sdl.renderer) (path : string)
    : (Tsdl.Sdl.texture * int * int) option =
  ensure_fixed_texture_renderer renderer;
  match Hashtbl.find_opt fixed_texture_cache path with
  | Some entry ->
      touch_fixed_texture path;
      Some entry
  | None ->
      (try
         ensure_image_init ();
         match Tsdl_image.Image.load path with
         | Ok surface ->
             let sw, sh = Tsdl.Sdl.get_surface_size surface in
             (match Tsdl.Sdl.create_texture_from_surface renderer surface with
              | Ok tex ->
                  Tsdl.Sdl.free_surface surface;
                  Hashtbl.replace fixed_texture_cache path (tex, sw, sh);
                  touch_fixed_texture path;
                  evict_fixed_textures ();
                  Some (tex, sw, sh)
              | Error _ ->
                  Tsdl.Sdl.free_surface surface;
                  None)
         | Error (`Msg e) ->
             eprintf "[Engine] fixed continuous image load failed (%s): %s
%!" path e;
             None
       with e ->
         eprintf "[Engine] fixed continuous render error (%s): %s
%!" path (Printexc.to_string e);
         None)

(** 将页面纹理按未旋转目标矩形绘制，只拷贝与画布可见区域的交集。
    高倍放大时页面通常远大于窗口，SDL 软件渲染若拷贝整张超大纹理再裁剪会明显阻塞；
    这里预先裁剪源/目标矩形，只处理真正可见的像素。 *)
let draw_fixed_texture_rot0 renderer tex sw sh dx dy dw dh cw ch =
  let x0 = max 0 dx in
  let y0 = max 0 dy in
  let x1 = min cw (dx + dw) in
  let y1 = min ch (dy + dh) in
  let w = x1 - x0 and h = y1 - y0 in
  if w > 0 && h > 0 && sw > 0 && sh > 0 && dw > 0 && dh > 0 then begin
    let dst = Tsdl.Sdl.Rect.create ~x:x0 ~y:y0 ~w ~h in
    if sw = dw && sh = dh then begin
      let sx = x0 - dx and sy = y0 - dy in
      if sx = 0 && sy = 0 && w = dw && h = dh then
        ignore (Tsdl.Sdl.render_copy renderer tex ~dst)
      else begin
        let src = Tsdl.Sdl.Rect.create ~x:sx ~y:sy ~w ~h in
        ignore (Tsdl.Sdl.render_copy renderer tex ~src ~dst)
      end
    end else begin
      let rx = float sw /. float dw in
      let ry = float sh /. float dh in
      let sx = max 0 (min (sw - 1) (int_of_float (Float.floor (float (x0 - dx) *. rx)))) in
      let sy = max 0 (min (sh - 1) (int_of_float (Float.floor (float (y0 - dy) *. ry)))) in
      let sw' = max 1 (min (sw - sx) (int_of_float (Float.ceil (float w *. rx)))) in
      let sh' = max 1 (min (sh - sy) (int_of_float (Float.ceil (float h *. ry)))) in
      let src = Tsdl.Sdl.Rect.create ~x:sx ~y:sy ~w:sw' ~h:sh' in
      ignore (Tsdl.Sdl.render_copy renderer tex ~src ~dst)
    end
  end

let render_fixed_page ?(fit : page_fit = Fit_page) ?(offset_x = 0)
    ?(offset_y = 0) ?(rotation : int = 0)
    ?(overlays : fixed_overlay list = [])
    ?(drawings : fixed_drawing list = [])
    (c : canvas) (image_path : string) : fixed_render_rect option =
  let (br, bg, bb) = c.bg_color in
  let rot = ((rotation mod 360) + 360) mod 360 in
  let rot = if rot = 90 || rot = 180 || rot = 270 then rot else 0 in
  let transform =
    if image_path = "" || not (Sys.file_exists image_path) then None
    else
      match load_image_size image_path with
      | None -> None
      | Some (sw, sh) ->
          let cw = max 1 c.width and ch = max 1 c.height in
          let swf = float (max 1 sw) and shf = float (max 1 sh) in
          let rotated = rot = 90 || rot = 270 in
          let rwf = if rotated then shf else swf in
          let rhf = if rotated then swf else shf in
          let base_scale = min (float cw /. rwf) (float ch /. rhf) in
          let scale =
            match fit with
            | Fit_page -> base_scale
            | Fit_width -> float cw /. rwf
            | Fit_actual -> 1.0
            | Fit_zoom z -> base_scale *. max 0.05 (min 16.0 z)
          in
          let dw = max 1 (int_of_float (rwf *. scale +. 0.5)) in
          let dh = max 1 (int_of_float (rhf *. scale +. 0.5)) in
          let dx, dy =
            match fit with
            | Fit_width -> (offset_x, offset_y)
            | _ -> ((cw - dw) / 2 + offset_x, (ch - dh) / 2 + offset_y)
          in
          let r = {
            fx_x = float dx; fx_y = float dy;
            fx_w = float dw; fx_h = float dh;
            fx_rotation = rot;
            fx_scale = scale;
            fx_base_scale = base_scale;
          } in
          Some (r, dx, dy, dw, dh)
  in
  Bogue.Sdl_area.clear c.area;
  Bogue.Sdl_area.add c.area ~name:"bg" (fun renderer ->
    ignore (Tsdl.Sdl.set_render_draw_color renderer br bg bb 255);
    ignore (Tsdl.Sdl.render_clear renderer));
  (match transform with
   | None -> ()
   | Some (r, dx, dy, dw, dh) ->
       Bogue.Sdl_area.add c.area ~name:"fixed_page" (fun renderer ->
         (try
            match get_fixed_texture renderer image_path with
            | Some (tex, sw, sh) ->
                let rotated = rot = 90 || rot = 270 in
                if rot = 0 then begin
                  draw_fixed_texture_rot0 renderer tex sw sh dx dy dw dh
                    c.width c.height
                end else begin
                  (* 未旋转纹理的显示尺寸：旋转 90/270 时宽高互换；
                     dst 为未旋转尺寸并居中于旋转后包围盒中心，绕中心旋转 *)
                  let uw = if rotated then dh else dw in
                  let uh = if rotated then dw else dh in
                  let cx = dx + dw / 2 in
                  let cy = dy + dh / 2 in
                  let dst = Tsdl.Sdl.Rect.create
                      ~x:(cx - uw / 2) ~y:(cy - uh / 2) ~w:uw ~h:uh in
                  ignore (Tsdl.Sdl.render_copy_ex renderer tex
                            (float rot) None Tsdl.Sdl.Flip.none ~dst)
                end
            | None -> ()
          with e ->
            eprintf "[Engine] fixed page render error (%s): %s
%!"
              image_path (Printexc.to_string e)));
       if overlays <> [] then
         Bogue.Sdl_area.add c.area ~name:"fixed_overlays" (fun renderer ->
           ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                     Tsdl.Sdl.Blend.mode_blend);
           let r = r in
           List.iter (fun (o : fixed_overlay) ->
             let (rx0, ry0, rx1, ry1) =
               rotate_normalized_rect r.fx_rotation
                 (o.fo_x0, o.fo_y0, o.fo_x1, o.fo_y1)
             in
             let x0 = dx + int_of_float (rx0 *. float dw +. 0.5) in
             let y0 = dy + int_of_float (ry0 *. float dh +. 0.5) in
             let x1 = dx + int_of_float (rx1 *. float dw +. 0.5) in
             let y1 = dy + int_of_float (ry1 *. float dh +. 0.5) in
             draw_fixed_overlay renderer ~x0 ~y0 ~x1 ~y1 o
           ) overlays;
           ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                     Tsdl.Sdl.Blend.mode_none));
       if drawings <> [] then
         Bogue.Sdl_area.add c.area ~name:"fixed_drawings" (fun renderer ->
           ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                     Tsdl.Sdl.Blend.mode_blend);
           List.iter (fun (d : fixed_drawing) ->
               draw_fixed_drawing renderer
                 ~x0:(float dx) ~y0:(float dy)
                 ~w:(float dw) ~h:(float dh)
                 ~rotation:r.fx_rotation d
             ) drawings;
           ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                     Tsdl.Sdl.Blend.mode_none)));
  Bogue.Sdl_area.update c.area;
  Bogue.Widget.update c.widget;
  match transform with
  | Some (r, _, _, _, _) -> Some r
  | None -> None

type fixed_continuous_page = {
  fcp_index : int;
  fcp_image_path : string;
  fcp_x : float;         (* 旋转后页面显示矩形（画布逻辑坐标） *)
  fcp_y : float;
  fcp_w : float;
  fcp_h : float;
  fcp_rotation : int;
  fcp_overlays : fixed_overlay list;
  fcp_drawings : fixed_drawing list;
}

(* 缩略图纹理缓存：尺寸很小，可缓存更多条目；仅供侧栏缩略图使用，
   与连续滚动的大页面纹理缓存分开，避免互相挤出 *)
let thumb_texture_cache :
    (string, Tsdl.Sdl.texture * int * int) Hashtbl.t = Hashtbl.create 32
let thumb_texture_order : string list ref = ref []
let thumb_texture_renderer : Tsdl.Sdl.renderer option ref = ref None
let thumb_texture_max = 40

let ensure_thumb_texture_renderer (renderer : Tsdl.Sdl.renderer) : unit =
  match !thumb_texture_renderer with
  | Some r when r == renderer -> ()
  | _ ->
      Hashtbl.clear thumb_texture_cache;
      thumb_texture_order := [];
      thumb_texture_renderer := Some renderer

let touch_thumb_texture (path : string) : unit =
  thumb_texture_order :=
    path :: List.filter (fun k -> k <> path) !thumb_texture_order

let evict_thumb_textures () : unit =
  let rec trim order =
    if List.length order > thumb_texture_max then
      match List.rev order with
      | oldest :: rest_rev ->
          (match Hashtbl.find_opt thumb_texture_cache oldest with
           | Some (tex, _, _) ->
               (try Tsdl.Sdl.destroy_texture tex with _ -> ())
           | None -> ());
          Hashtbl.remove thumb_texture_cache oldest;
          trim (List.rev rest_rev)
      | [] -> []
    else order
  in
  thumb_texture_order := trim !thumb_texture_order

let get_thumb_texture (renderer : Tsdl.Sdl.renderer) (path : string)
    : (Tsdl.Sdl.texture * int * int) option =
  ensure_thumb_texture_renderer renderer;
  match Hashtbl.find_opt thumb_texture_cache path with
  | Some entry ->
      touch_thumb_texture path;
      Some entry
  | None ->
      (try
         ensure_image_init ();
         match Tsdl_image.Image.load path with
         | Ok surface ->
             let sw, sh = Tsdl.Sdl.get_surface_size surface in
             (match Tsdl.Sdl.create_texture_from_surface renderer surface with
              | Ok tex ->
                  Tsdl.Sdl.free_surface surface;
                  Hashtbl.replace thumb_texture_cache path (tex, sw, sh);
                  touch_thumb_texture path;
                  evict_thumb_textures ();
                  Some (tex, sw, sh)
              | Error _ ->
                  Tsdl.Sdl.free_surface surface;
                  None)
         | Error (`Msg e) ->
             eprintf "[Engine] thumbnail image load failed (%s): %s
%!" path e;
             None
       with e ->
         eprintf "[Engine] thumbnail render error (%s): %s
%!" path (Printexc.to_string e);
         None)

(* 连续垂直滚动渲染：把背景、可见页图像及叠加层放进同一个绘制元素，
   避免 Bogue SdlArea 50ms 超时把一次重绘拆到两帧而出现页面闪烁 *)
let render_fixed_continuous (c : canvas) (pages : fixed_continuous_page list)
    : unit =
  let (br, bg, bb) = c.bg_color in
  Bogue.Sdl_area.clear c.area;
  Bogue.Sdl_area.add c.area ~name:"fixed_continuous" (fun renderer ->
    ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
              Tsdl.Sdl.Blend.mode_none);
    ignore (Tsdl.Sdl.set_render_draw_color renderer br bg bb 255);
    ignore (Tsdl.Sdl.render_clear renderer);
    List.iter (fun (p : fixed_continuous_page) ->
      let rot = ((p.fcp_rotation mod 360) + 360) mod 360 in
      let rot = if rot = 90 || rot = 180 || rot = 270 then rot else 0 in
      if p.fcp_image_path <> "" then begin
        (try
           match get_fixed_texture renderer p.fcp_image_path with
           | Some (tex, sw, sh) ->
               let dx = int_of_float (Float.round p.fcp_x) in
               let dy = int_of_float (Float.round p.fcp_y) in
               let dw = max 1 (int_of_float (Float.round p.fcp_w)) in
               let dh = max 1 (int_of_float (Float.round p.fcp_h)) in
               let rotated = rot = 90 || rot = 270 in
               if rot = 0 then begin
                 draw_fixed_texture_rot0 renderer tex sw sh dx dy dw dh
                   c.width c.height
               end else begin
                 let uw = if rotated then dh else dw in
                 let uh = if rotated then dw else dh in
                 let cx = dx + dw / 2 in
                 let cy = dy + dh / 2 in
                 let dst = Tsdl.Sdl.Rect.create
                     ~x:(cx - uw / 2) ~y:(cy - uh / 2) ~w:uw ~h:uh in
                 ignore (Tsdl.Sdl.render_copy_ex renderer tex
                           (float rot) None Tsdl.Sdl.Flip.none ~dst)
               end
           | None -> ()
         with e ->
           eprintf "[Engine] fixed continuous render error (%s): %s
%!" p.fcp_image_path (Printexc.to_string e))
      end;
      if p.fcp_overlays <> [] then begin
        ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                  Tsdl.Sdl.Blend.mode_blend);
        List.iter (fun (o : fixed_overlay) ->
          let (rx0, ry0, rx1, ry1) =
            rotate_normalized_rect rot
              (o.fo_x0, o.fo_y0, o.fo_x1, o.fo_y1)
          in
          let x0 = int_of_float (Float.round (p.fcp_x +. rx0 *. p.fcp_w)) in
          let y0 = int_of_float (Float.round (p.fcp_y +. ry0 *. p.fcp_h)) in
          let x1 = int_of_float (Float.round (p.fcp_x +. rx1 *. p.fcp_w)) in
          let y1 = int_of_float (Float.round (p.fcp_y +. ry1 *. p.fcp_h)) in
          draw_fixed_overlay renderer ~x0 ~y0 ~x1 ~y1 o
        ) p.fcp_overlays;
        ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                  Tsdl.Sdl.Blend.mode_none)
      end;
      if p.fcp_drawings <> [] then begin
        ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                  Tsdl.Sdl.Blend.mode_blend);
        List.iter (fun (d : fixed_drawing) ->
            draw_fixed_drawing renderer
              ~x0:p.fcp_x ~y0:p.fcp_y ~w:p.fcp_w ~h:p.fcp_h
              ~rotation:rot d
          ) p.fcp_drawings;
        ignore (Tsdl.Sdl.set_render_draw_blend_mode renderer
                  Tsdl.Sdl.Blend.mode_none)
      end
    ) pages);
  Bogue.Sdl_area.update c.area;
  Bogue.Widget.update c.widget

(** 只更新选区/闪烁图层（复用缓存页内容），用于拖动划词时的实时反馈 *)
let update_marks (c : canvas) (marks : (int * int * (int * int * int)) list) : unit =
  c.marks <- marks;
  Bogue.Sdl_area.update c.area;
  Bogue.Widget.update c.widget

(** 只更新高亮/笔记下划线叠加层（复用缓存页内容），增删笔记时避免整页重绘 *)
let update_underlines (c : canvas) (underlines : text_annotation list) : unit =
  c.underlines <- underlines;
  Bogue.Sdl_area.update c.area;
  Bogue.Widget.update c.widget

(** 同时更新高亮/笔记叠加层与选区/闪烁层：新增或改色后清掉旧的选区预览 *)
let update_marks_and_underlines (c : canvas)
    (marks : (int * int * (int * int * int)) list)
    (underlines : text_annotation list) : unit =
  c.marks <- marks;
  c.underlines <- underlines;
  Bogue.Sdl_area.update c.area;
  Bogue.Widget.update c.widget

let widget (c : canvas) = c.widget
