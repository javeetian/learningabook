(** TXT / 纯文本解析器。 *)

open Book_format

(* ── 基础工具 ── *)

let sub (s : string) (off : int) (len : int) : string =
  let n = String.length s in
  if len <= 0 || off < 0 || off >= n then ""
  else
    let len = min len (n - off) in
    String.sub s off len

let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012'

let trim_ws (s : string) : string =
  let n = String.length s in
  let a = ref 0 in
  while !a < n && is_space s.[!a] do incr a done;
  let b = ref (n - 1) in
  while !b >= !a && is_space s.[!b] do decr b done;
  if !b < !a then "" else String.sub s !a (!b - !a + 1)

let starts_with (s : string) (pre : string) : bool =
  let n = String.length s and m = String.length pre in
  n >= m && String.sub s 0 m = pre

let contains_sub (s : string) (needle : string) : bool =
  let n = String.length s and m = String.length needle in
  if m = 0 then true
  else if m > n then false
  else begin
    let rec loop i =
      if i + m > n then false
      else if String.sub s i m = needle then true
      else loop (i + 1)
    in
    loop 0
  end

let utf8_add (buf : Buffer.t) (cp : int) : unit =
  if cp < 0 || cp > 0x10FFFF || (cp >= 0xD800 && cp <= 0xDFFF) then ()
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

let utf8_decode_at (s : string) (i : int) : int * int =
  let n = String.length s in
  if i < 0 || i >= n then (0, 0)
  else
    let c = Char.code s.[i] in
    if c < 0x80 then (c, 1)
    else if c < 0xE0 && i + 1 < n then
      (((c land 0x1F) lsl 6) lor (Char.code s.[i + 1] land 0x3F), 2)
    else if c < 0xF0 && i + 2 < n then
      (((c land 0x0F) lsl 12)
       lor ((Char.code s.[i + 1] land 0x3F) lsl 6)
       lor (Char.code s.[i + 2] land 0x3F), 3)
    else if i + 3 < n then
      (((c land 0x07) lsl 18)
       lor ((Char.code s.[i + 1] land 0x3F) lsl 12)
       lor ((Char.code s.[i + 2] land 0x3F) lsl 6)
       lor (Char.code s.[i + 3] land 0x3F), 4)
    else (c, 1)

let is_cjk_cp cp =
  (cp >= 0x2E80 && cp <= 0x9FFF)
  || (cp >= 0xF900 && cp <= 0xFAFF)
  || (cp >= 0xFE30 && cp <= 0xFE4F)
  || (cp >= 0xFF00 && cp <= 0xFFEF)
  || (cp >= 0x20000 && cp <= 0x2FA1F)

let first_cp_is_cjk (s : string) : bool =
  if s = "" then false
  else let cp, _ = utf8_decode_at s 0 in is_cjk_cp cp

let last_cp_is_cjk (s : string) : bool =
  let n = String.length s in
  let i = ref (n - 1) in
  while !i > 0 && Char.code s.[!i] land 0xC0 = 0x80 do decr i done;
  if !i < 0 || !i >= n then false
  else let cp, _ = utf8_decode_at s !i in is_cjk_cp cp

let smart_join (a : string) (b : string) : string =
  let a = trim_ws a and b = trim_ws b in
  if a = "" then b
  else if b = "" then a
  else if last_cp_is_cjk a && first_cp_is_cjk b then a ^ b
  else a ^ " " ^ b

let normalize_paragraph (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let last_space = ref true in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if is_space c then begin
      if not !last_space && Buffer.length buf > 0 then Buffer.add_char buf ' ';
      last_space := true;
      incr i
    end else begin
      Buffer.add_char buf c;
      last_space := false;
      incr i
    end
  done;
  let out = Buffer.contents buf in
  let len = String.length out in
  if len > 0 && out.[len - 1] = ' ' then String.sub out 0 (len - 1) else out

let utf8_length (s : string) : int =
  let n = String.length s in
  let i = ref 0 and count = ref 0 in
  while !i < n do
    let _, len = utf8_decode_at s !i in
    i := !i + max 1 len;
    incr count
  done;
  !count

let truncate_utf8_chars (s : string) (max_chars : int) : string =
  let n = String.length s in
  let i = ref 0 and count = ref 0 in
  while !i < n && !count < max_chars do
    let _, len = utf8_decode_at s !i in
    i := min n (!i + max 1 len);
    incr count
  done;
  if !i >= n then s else String.sub s 0 !i ^ "…"

(* ── 编码检测与解码 ── *)

let valid_utf8 (s : string) : bool =
  let n = String.length s in
  let i = ref 0 and ok = ref true in
  while !i < n && !ok do
    let c = Char.code s.[!i] in
    if c < 0x80 then incr i
    else begin
      let len =
        if c >= 0xC2 && c <= 0xDF then 2
        else if c >= 0xE0 && c <= 0xEF then 3
        else if c >= 0xF0 && c <= 0xF4 then 4
        else 0
      in
      if len = 0 || !i + len > n then ok := false
      else begin
        let good = ref true in
        for k = 1 to len - 1 do
          let cc = Char.code s.[!i + k] in
          if cc land 0xC0 <> 0x80 then good := false
        done;
        if not !good then ok := false else i := !i + len
      end
    end
  done;
  !ok

let decode_utf16 ~(big_endian : bool) (s : string) : string =
  let n = String.length s in
  let start =
    if n >= 2 then
      if big_endian && s.[0] = '\xfe' && s.[1] = '\xff' then 2
      else if (not big_endian) && s.[0] = '\xff' && s.[1] = '\xfe' then 2
      else 0
    else 0
  in
  let buf = Buffer.create (String.length s) in
  let i = ref start in
  let read16 () =
    if !i + 1 >= n then None
    else begin
      let a = Char.code s.[!i] and b = Char.code s.[!i + 1] in
      i := !i + 2;
      Some (if big_endian then (a lsl 8) lor b else (b lsl 8) lor a)
    end
  in
  let rec loop () =
    match read16 () with
    | None -> ()
    | Some u ->
        if u >= 0xd800 && u <= 0xdbff then begin
          match read16 () with
          | Some u2 when u2 >= 0xdc00 && u2 <= 0xdfff ->
              utf8_add buf (0x10000 + ((u - 0xd800) lsl 10) + (u2 - 0xdc00));
              loop ()
          | Some u2 ->
              utf8_add buf u;
              utf8_add buf u2;
              loop ()
          | None -> utf8_add buf u
        end else begin
          utf8_add buf u;
          loop ()
        end
  in
  loop ();
  Buffer.contents buf

let gbk_looks_valid (s : string) : bool =
  let n = String.length s in
  let i = ref 0 and pairs = ref 0 and ok = ref true in
  while !i < n && !ok do
    let b = Char.code s.[!i] in
    if b < 0x80 then incr i
    else if b >= 0x81 && b <= 0xfe then begin
      if !i + 1 < n then begin
        let b2 = Char.code s.[!i + 1] in
        if b2 >= 0x40 && b2 <= 0xfe && b2 <> 0x7f then begin
          incr pairs;
          i := !i + 2
        end else ok := false
      end else ok := false
    end else ok := false
  done;
  !ok && !pairs > 0

let mostly_cyrillic_cp1251 (s : string) : bool =
  let high = ref 0 and cyr = ref 0 in
  String.iter (fun c ->
    let b = Char.code c in
    if b >= 0x80 then begin
      incr high;
      if b >= 0xc0 then incr cyr
    end
  ) s;
  !high > 0 && !cyr * 10 >= !high * 8

let detect_utf16_without_bom (s : string)
    : [ `Utf16le | `Utf16be | `None ] =
  let n = String.length s in
  if n < 8 || n mod 2 <> 0 then `None
  else begin
    let zeros_even = ref 0 and zeros_odd = ref 0 in
    for i = 0 to (min n 4096) - 1 do
      if s.[i] = '\000' then
        if i mod 2 = 0 then incr zeros_even else incr zeros_odd
    done;
    let lim = min n 4096 in
    if !zeros_odd * 5 > lim then `Utf16le
    else if !zeros_even * 5 > lim then `Utf16be
    else `None
  end

let decode_text (raw : string) : string =
  let n = String.length raw in
  if n >= 3 && raw.[0] = '\xef' && raw.[1] = '\xbb' && raw.[2] = '\xbf' then
    sub raw 3 (n - 3)
  else if n >= 2 && raw.[0] = '\xff' && raw.[1] = '\xfe' then
    decode_utf16 ~big_endian:false raw
  else if n >= 2 && raw.[0] = '\xfe' && raw.[1] = '\xff' then
    decode_utf16 ~big_endian:true raw
  else
    match detect_utf16_without_bom raw with
    | `Utf16le -> decode_utf16 ~big_endian:false raw
    | `Utf16be -> decode_utf16 ~big_endian:true raw
    | `None ->
        if valid_utf8 raw then raw
        else if gbk_looks_valid raw then begin
          let r = Txt_encoding.decode_bytes 54936 raw in
          if r <> "" then r
          else Txt_encoding.decode_bytes 936 raw
        end else if mostly_cyrillic_cp1251 raw then
          Txt_encoding.decode_bytes 1251 raw
        else
          Txt_encoding.decode_bytes 936 raw

let split_lines (s : string) : string array =
  let n = String.length s in
  let buf = Buffer.create n in
  let lines = ref [] in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if c = '\r' then begin
      if !i + 1 < n && s.[!i + 1] = '\n' then incr i;
      lines := Buffer.contents buf :: !lines;
      Buffer.clear buf;
      incr i
    end else if c = '\n' then begin
      lines := Buffer.contents buf :: !lines;
      Buffer.clear buf;
      incr i
    end else begin
      Buffer.add_char buf c;
      incr i
    end
  done;
  if Buffer.length buf > 0 || !lines = [] then
    lines := Buffer.contents buf :: !lines;
  Array.of_list (List.rev !lines)

(* ── 章节标题识别 ── *)

type heading_kind = VolumeHeading | ChapterHeading

let is_cn_numeral_cp cp =
  (cp >= 0x30 && cp <= 0x39)
  || (cp >= 0xFF10 && cp <= 0xFF19)
  || (cp = 0x96F6) (* 零 *)
  || (cp = 0x3007) (* 〇 *)
  || (cp = 0x4E00) (* 一 *)
  || (cp = 0x4E8C) (* 二 *)
  || (cp = 0x4E09) (* 三 *)
  || (cp = 0x56DB) (* 四 *)
  || (cp = 0x4E94) (* 五 *)
  || (cp = 0x516D) (* 六 *)
  || (cp = 0x4E03) (* 七 *)
  || (cp = 0x516B) (* 八 *)
  || (cp = 0x4E5D) (* 九 *)
  || (cp = 0x5341) (* 十 *)
  || (cp = 0x767E) (* 百 *)
  || (cp = 0x5343) (* 千 *)
  || (cp = 0x4E07) (* 万 *)
  || (cp = 0x4E24) (* 两 *)

let volume_word_cp = function
  | 0x5377 (* 卷 *) | 0x90E8 (* 部 *) | 0x7BC7 (* 篇 *) | 0x96C6 (* 集 *) -> true
  | _ -> false

let section_word_cp = function
  | 0x7AE0 (* 章 *) | 0x8282 (* 节 *) | 0x56DE (* 回 *) | 0x5E55 (* 幕 *) -> true
  | 0x5377 | 0x90E8 | 0x7BC7 | 0x96C6 -> true
  | _ -> false

let special_cn_headings = [
  "序章"; "序言"; "前言"; "楔子"; "引子"; "尾声"; "后记"; "番外";
  "附录"; "致谢"; "引言"; "终章"; "结局"; "正文";
]

let special_en_headings = [
  "prologue"; "epilogue"; "preface"; "introduction"; "foreword";
  "afterword"; "appendix"; "contents"; "conclusion";
]

let parse_cn_numbered_heading (t : string) : heading_kind option =
  if not (starts_with t "第") then None
  else begin
    let n = String.length t in
    let i = ref 3 in  (* "第" UTF-8 3 字节 *)
    let digits = ref 0 in
    let rec loop () =
      if !i >= n then ()
      else begin
        let cp, len = utf8_decode_at t !i in
        if is_cn_numeral_cp cp then begin
          incr digits;
          i := !i + max 1 len;
          loop ()
        end else if cp = 0x20 || cp = 0x09 || cp = 0x3000 then begin
          i := !i + max 1 len;
          loop ()
        end
      end
    in
    loop ();
    if !digits = 0 then None
    else begin
      let cp, _ = utf8_decode_at t !i in
      if section_word_cp cp then
        if volume_word_cp cp then Some VolumeHeading else Some ChapterHeading
      else None
    end
  end

let heading_of_line (line : string) : (heading_kind * string) option =
  let t = trim_ws line in
  if t = "" then None
  else begin
    let chars = utf8_length t in
    if chars > 50 || String.length t > 200 then None
    else if contains_sub t "。" || contains_sub t "；" then None
    else
      let lower = String.lowercase_ascii t in
      let special_some caps =
        List.find_opt (fun s -> starts_with lower s || starts_with t s) caps
      in
      if special_some special_cn_headings <> None
         || special_some special_en_headings <> None then
        Some (ChapterHeading, t)
      else
        match parse_cn_numbered_heading t with
        | Some kind -> Some (kind, t)
        | None ->
            (* 英文 Chapter / Part / Book / Volume 标题 *)
            let word_prefix word =
              starts_with lower word
              && (String.length lower = String.length word
                  || (let c = lower.[String.length word] in
                      c = ' ' || c = '\t' || c = ':' || c = '.' || (c >= '0' && c <= '9')))
            in
            if word_prefix "chapter" then Some (ChapterHeading, t)
            else if word_prefix "part" || word_prefix "book" || word_prefix "volume"
            then Some (VolumeHeading, t)
            else None
  end

(* ── 段落提取 ── *)

let paragraphs_of_lines (lines : string array) (start : int) (stop : int)
    : paragraph list =
  let paras = ref [] in
  let cur = ref [] in
  let flush () =
    match List.rev !cur with
    | [] -> ()
    | parts ->
        let text =
          List.fold_left smart_join "" parts |> normalize_paragraph
        in
        cur := [];
        if text <> "" then paras := { p_text = text; p_tag = "p" } :: !paras
  in
  for idx = start to stop - 1 do
    let line = trim_ws lines.(idx) in
    if line = "" then flush ()
    else cur := line :: !cur
  done;
  flush ();
  List.rev !paras

let sum_chars (chapters : chapter list) : int =
  List.fold_left (fun acc ch ->
    List.fold_left (fun a p -> a + String.length p.p_text) acc ch.c_paragraphs
  ) 0 chapters

let parse (path : string) : (document, string) result =
  try
    let ic = open_in_bin path in
    let raw =
      Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
        really_input_string ic (in_channel_length ic))
    in
    let text = decode_text raw in
    let lines = split_lines text in
    let n = Array.length lines in
    let base = Filename.basename path in
    let file_title =
      try Filename.chop_extension base with Invalid_argument _ -> base
    in
    let doc_title = if file_title <> "" then file_title else "Unknown" in
    let headings =
      let acc = ref [] in
      for idx = 0 to n - 1 do
        match heading_of_line lines.(idx) with
        | Some (kind, title) -> acc := (idx, kind, title) :: !acc
        | None -> ()
      done;
      List.rev !acc
    in
    let has_volume =
      List.exists (fun (_, kind, _) -> kind = VolumeHeading) headings
    in
    let chapters =
      if headings = [] then begin
        let paras = paragraphs_of_lines lines 0 n in
        if paras = [] then []
        else [{ c_title = doc_title; c_paragraphs = paras;
                c_depth = 0; c_is_cover = false }]
      end else begin
        let chapters = ref [] in
        let first_idx = match headings with (i, _, _) :: _ -> i | [] -> n in
        if first_idx > 0 then begin
          let paras = paragraphs_of_lines lines 0 first_idx in
          if paras <> [] then
            chapters := { c_title = doc_title; c_paragraphs = paras;
                          c_depth = 0; c_is_cover = false } :: !chapters
        end;
        let arr = Array.of_list headings in
        let hn = Array.length arr in
        for j = 0 to hn - 1 do
          let (idx, kind, title) = arr.(j) in
          let stop = if j + 1 < hn then
            let (next_idx, _, _) = arr.(j + 1) in next_idx
          else n in
          let paras = paragraphs_of_lines lines idx stop in
          if paras <> [] then begin
            let depth =
              if has_volume then (if kind = VolumeHeading then 0 else 1)
              else 0
            in
            let title =
              let t = trim_ws title in
              if t = "" then doc_title else truncate_utf8_chars t 80
            in
            chapters := { c_title = title; c_paragraphs = paras;
                          c_depth = depth; c_is_cover = false } :: !chapters
          end
        done;
        List.rev !chapters
      end
    in
    if chapters = [] then Error "TXT file contains no readable text"
    else begin
      let total_chars = sum_chars chapters in
      Ok {
        title = doc_title;
        author = "Unknown";
        chapters;
        total_chars;
        cover_image = None;
      }
    end
  with exn -> Error (Printexc.to_string exn)
