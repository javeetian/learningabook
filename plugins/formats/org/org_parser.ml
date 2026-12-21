(** Emacs Org mode（.org）解析器。 *)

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

let ltrim_spaces (s : string) : string =
  let n = String.length s in
  let i = ref 0 in
  while !i < n && (s.[!i] = ' ' || s.[!i] = '\t') do incr i done;
  String.sub s !i (n - !i)

let leading_spaces (s : string) : int =
  let n = String.length s in
  let i = ref 0 in
  while !i < n && (s.[!i] = ' ' || s.[!i] = '\t') do incr i done;
  !i

let collapse_spaces (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let last_space = ref true in
  String.iter (fun c ->
    if is_space c then begin
      if not !last_space && Buffer.length buf > 0 then Buffer.add_char buf ' ';
      last_space := true
    end else begin
      Buffer.add_char buf c;
      last_space := false
    end
  ) s;
  trim_ws (Buffer.contents buf)

let starts_with (s : string) (pre : string) : bool =
  let n = String.length s and m = String.length pre in
  n >= m && String.sub s 0 m = pre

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

let utf8_char_length c =
  if c < 0x80 then 1
  else if c < 0xE0 then 2
  else if c < 0xF0 then 3
  else 4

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

let truncate_utf8_chars (s : string) (max_chars : int) : string =
  let n = String.length s in
  let i = ref 0 and count = ref 0 in
  while !i < n && !count < max_chars do
    let len = utf8_char_length (Char.code s.[!i]) in
    i := min n (!i + max 1 len);
    incr count
  done;
  if !i >= n then s else String.sub s 0 !i ^ "…"

let normalize_text (s : string) : string =
  let n = String.length s in
  let buf = Buffer.create n in
  let last_space = ref true in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if c = '\001' then begin
      let j = ref (!i + 1) in
      while !j < n && s.[!j] <> '\002' do incr j done;
      let end_pos = if !j < n then !j + 1 else n in
      Buffer.add_substring buf s !i (end_pos - !i);
      last_space := false;
      i := end_pos
    end else if is_space c then begin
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

let sanitize_plain_title (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if c = '\001' then begin
      let j = ref (!i + 1) in
      while !j < n && s.[!j] <> '\002' do incr j done;
      i := if !j < n then !j + 1 else n;
      Buffer.add_char buf ' '
    end else begin
      let code = Char.code c in
      if code >= 32 || c = '\t' then Buffer.add_char buf c
      else Buffer.add_char buf ' ';
      incr i
    end
  done;
  collapse_spaces (Buffer.contents buf)

let inline_image_prefix = "\001IMGI:"
let block_image_prefix = "\001IMG:"

let only_inline_images (s : string) : string list option =
  let n = String.length s in
  let plen = String.length inline_image_prefix in
  let rec loop pos acc =
    if pos >= n then
      if acc = [] then None else Some (List.rev acc)
    else
      let c = s.[pos] in
      if is_space c then loop (pos + 1) acc
      else if pos + plen <= n
              && String.sub s pos plen = inline_image_prefix then begin
        match String.index_from_opt s (pos + plen) '\002' with
        | Some j ->
            let path = String.sub s (pos + plen) (j - pos - plen) in
            if path = "" then None else loop (j + 1) (path :: acc)
        | None -> None
      end else None
  in
  loop 0 []

(* ── 编码与行拆分 ── *)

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

let decode_bytes (raw : string) : string =
  let n = String.length raw in
  if n >= 3 && raw.[0] = '\xef' && raw.[1] = '\xbb' && raw.[2] = '\xbf' then
    sub raw 3 (n - 3)
  else if n >= 2 && raw.[0] = '\xff' && raw.[1] = '\xfe' then
    decode_utf16 ~big_endian:false raw
  else if n >= 2 && raw.[0] = '\xfe' && raw.[1] = '\xff' then
    decode_utf16 ~big_endian:true raw
  else raw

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

(* ── 图片解析 ── *)

let hex_value c =
  if c >= '0' && c <= '9' then Char.code c - 48
  else if c >= 'a' && c <= 'f' then Char.code c - 97 + 10
  else if c >= 'A' && c <= 'F' then Char.code c - 65 + 10
  else -1

let percent_decode (s : string) : string =
  let n = String.length s in
  let buf = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    if s.[!i] = '%' && !i + 2 < n then begin
      let hi = hex_value s.[!i + 1] and lo = hex_value s.[!i + 2] in
      if hi >= 0 && lo >= 0 then begin
        Buffer.add_char buf (Char.chr ((hi lsl 4) lor lo));
        i := !i + 3
      end else begin
        Buffer.add_char buf s.[!i];
        incr i
      end
    end else begin
      Buffer.add_char buf s.[!i];
      incr i
    end
  done;
  Buffer.contents buf

let looks_like_image_path (path : string) : bool =
  let lower = String.lowercase_ascii path in
  let exts = [".png"; ".jpg"; ".jpeg"; ".gif"; ".bmp"; ".webp"; ".svg"] in
  List.exists (fun ext ->
    let n = String.length lower and m = String.length ext in
    n >= m && String.sub lower (n - m) m = ext
  ) exts

let resolve_file_target ~(org_path : string) (target : string) : string option =
  let target = trim_ws target in
  let lower = String.lowercase_ascii target in
  if target = "" || starts_with lower "http://" || starts_with lower "https://"
     || starts_with lower "ftp://" || starts_with lower "mailto:"
     || starts_with lower "doi:" || starts_with lower "id:"
  then None
  else begin
    let target =
      if starts_with lower "file:" then sub target 5 (String.length target - 5)
      else target
    in
    (* 去掉 ::*heading 搜索后缀与 ?/# 参数 *)
    let target =
      let rec cut i =
        if i + 1 < String.length target
           && target.[i] = ':' && target.[i + 1] = ':' then i
        else if i >= String.length target then i
        else if target.[i] = '?' || target.[i] = '#' then i
        else cut (i + 1)
      in
      let c = cut 0 in
      sub target 0 c
    in
    let decoded = percent_decode target in
    let decoded = String.map (fun c -> if c = '\\' then '/' else c) decoded in
    let path =
      if Filename.is_relative decoded then
        Filename.concat (Filename.dirname org_path) decoded
      else decoded
    in
    if Sys.file_exists path && not (Sys.is_directory path) then Some path
    else None
  end

let resolve_image_target ~org_path target =
  let raw = trim_ws target in
  let lower = String.lowercase_ascii raw in
  let raw_no_file =
    if starts_with lower "file:" then sub raw 5 (String.length raw - 5) else raw
  in
  if looks_like_image_path raw_no_file || looks_like_image_path raw then
    match resolve_file_target ~org_path raw with
    | Some path -> Some path
    | None -> None
  else None

(* ── 行内链接/格式解析 ── *)

let is_punct_cp cp =
  (cp >= 0x21 && cp <= 0x2f)
  || (cp >= 0x3a && cp <= 0x40)
  || (cp >= 0x5b && cp <= 0x60)
  || (cp >= 0x7b && cp <= 0x7e)
  || (cp >= 0x2000 && cp <= 0x206f)
  || (cp >= 0x3000 && cp <= 0x303f)
  || (cp >= 0xff00 && cp <= 0xff0f)
  || (cp >= 0xff1a && cp <= 0xff20)
  || (cp >= 0xff3b && cp <= 0xff40)
  || (cp >= 0xff5b && cp <= 0xff65)
  || cp = 0x00a0

let is_unicode_space_cp cp =
  cp = 0x20 || cp = 0x09 || cp = 0x0a || cp = 0x0d || cp = 0x3000 || cp = 0x00a0

let cp_before (s : string) (i : int) : int =
  if i <= 0 then -1
  else begin
    let j = ref (min (String.length s - 1) (i - 1)) in
    while !j > 0 && Char.code s.[!j] land 0xC0 = 0x80 do decr j done;
    let cp, _ = utf8_decode_at s !j in
    cp
  end

let cp_at (s : string) (i : int) : int =
  if i < 0 || i >= String.length s then -1
  else let cp, _ = utf8_decode_at s i in cp

let is_boundary_cp cp =
  cp < 0 || is_unicode_space_cp cp || is_punct_cp cp

let pretty_target target =
  let t = trim_ws target in
  let lower = String.lowercase_ascii t in
  if starts_with lower "file:" then sub t 5 (String.length t - 5) else t

let rec render_inline ~(org_path : string) (s : string) : string =
  let n = String.length s in
  let buf = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if c = '[' && !i + 1 < n && s.[!i + 1] = '[' then begin
      (* [[target]] 或 [[target][description]] *)
      let close =
        let rec find j =
          if j + 1 >= n then None
          else if s.[j] = ']' && s.[j + 1] = ']' then Some j
          else find (j + 1)
        in
        find (!i + 2)
      in
      match close with
      | None ->
          Buffer.add_char buf '[';
          incr i
      | Some close_pos ->
          let inside = sub s (!i + 2) (close_pos - !i - 2) in
          let target, desc =
            let inside_n = String.length inside in
            let rec find_sep j =
              if j + 1 >= inside_n then None
              else if inside.[j] = ']' && inside.[j + 1] = '[' then Some j
              else find_sep (j + 1)
            in
            match find_sep 0 with
            | Some sep ->
                let t = sub inside 0 sep in
                let d = sub inside (sep + 2) (inside_n - sep - 2) in
                (t, d)
            | None -> (inside, "")
          in
          (match resolve_image_target ~org_path target with
           | Some img_path ->
               Buffer.add_string buf (inline_image_prefix ^ img_path ^ "\002")
           | None ->
               let text = if trim_ws desc <> "" then desc else pretty_target target in
               Buffer.add_string buf (render_inline ~org_path text));
          i := close_pos + 2
    end else if c = '*' || c = '_' || c = '~' || c = '=' then begin
      let prev_cp = cp_before s !i in
      let next_cp = cp_at s (!i + 1) in
      let opening =
        is_boundary_cp prev_cp
        && next_cp >= 0 && not (is_unicode_space_cp next_cp)
        && (!i + 1 >= n || s.[!i + 1] <> c)
      in
      let closing =
        prev_cp >= 0 && not (is_unicode_space_cp prev_cp)
        && (!i = 0 || s.[!i - 1] <> c)
        && is_boundary_cp next_cp
      in
      if opening || closing then incr i
      else begin
        Buffer.add_char buf c;
        incr i
      end
    end else begin
      Buffer.add_char buf c;
      incr i
    end
  done;
  Buffer.contents buf

(* ── 块级辅助 ── *)

let block_begin_type (line : string) : string option =
  let t = String.trim line in
  let lower = String.lowercase_ascii t in
  if starts_with lower "#+begin_" then begin
    let rest = sub lower 8 (String.length lower - 8) in
    let token =
      let n = String.length rest in
      let i = ref 0 in
      while !i < n && not (is_space rest.[!i]) do incr i done;
      String.sub rest 0 !i
    in
    if token = "" then None else Some token
  end else None

let block_end_matches (line : string) (kind : string) : bool =
  let t = String.lowercase_ascii (String.trim line) in
  if starts_with t "#+end_" then begin
    let rest = sub t 6 (String.length t - 6) in
    let token =
      let n = String.length rest in
      let i = ref 0 in
      while !i < n && not (is_space rest.[!i]) do incr i done;
      String.sub rest 0 !i
    in
    token = kind
  end else false

let is_keyword_line (line : string) : bool =
  starts_with (ltrim_spaces line) "#+"

let is_comment_line (line : string) : bool =
  let l = ltrim_spaces line in
  l = "#" || starts_with l "# " || starts_with l "#\t"

let is_planning_line (line : string) : bool =
  let t = String.uppercase_ascii (ltrim_spaces line) in
  starts_with t "SCHEDULED:" || starts_with t "DEADLINE:" || starts_with t "CLOSED:"

let is_drawer_start (line : string) : bool =
  let t = trim_ws line in
  let n = String.length t in
  if n < 3 || t.[0] <> ':' || t.[n - 1] <> ':' then false
  else begin
    let ok = ref true and has_upper = ref false in
    for i = 1 to n - 2 do
      let c = t.[i] in
      if c >= 'A' && c <= 'Z' then has_upper := true
      else if (c >= '0' && c <= '9') || c = '_' || c = '-' then ()
      else ok := false
    done;
    !ok && !has_upper
  end

let is_hr_line (line : string) : bool =
  let t = trim_ws line in
  let n = String.length t in
  n >= 5 &&
  let all_dash = ref true in
  String.iter (fun c -> if c <> '-' then all_dash := false) t;
  !all_dash

let is_table_line (line : string) : bool =
  String.length (ltrim_spaces line) > 0 && (ltrim_spaces line).[0] = '|'

let split_table_row (line : string) : string list =
  let t = trim_ws line in
  let n = String.length t in
  let t = if n > 0 && t.[0] = '|' then sub t 1 (n - 1) else t in
  let m = String.length t in
  let t = if m > 0 && t.[m - 1] = '|' then sub t 0 (m - 1) else t in
  let cells = ref [] and buf = Buffer.create 32 in
  String.iter (fun c ->
    if c = '|' then begin
      cells := trim_ws (Buffer.contents buf) :: !cells;
      Buffer.clear buf
    end else Buffer.add_char buf c
  ) t;
  cells := trim_ws (Buffer.contents buf) :: !cells;
  List.rev !cells

let is_table_separator_row (cells : string list) : bool =
  cells <> [] &&
  List.for_all (fun cell ->
    let cell = trim_ws cell in
    cell <> "" &&
    let has_dash = ref false and ok = ref true in
    String.iter (fun c ->
      if c = '-' then has_dash := true
      else if c <> '+' && c <> ':' && c <> ' ' && c <> '\t' then ok := false
    ) cell;
    !ok && !has_dash
  ) cells

let parse_list_marker (line : string) : (int * string * string) option =
  let n = String.length line in
  let i = ref 0 in
  while !i < n && !i < 24 && (line.[!i] = ' ' || line.[!i] = '\t') do incr i done;
  let indent = !i in
  if !i >= n then None
  else if (line.[!i] = '-' || line.[!i] = '+' || line.[!i] = '*')
          && !i + 1 < n && is_space line.[!i + 1] then
    Some (indent, "• ", trim_ws (sub line (!i + 1) (n - !i - 1)))
  else if line.[!i] >= '0' && line.[!i] <= '9' then begin
    let j = ref !i in
    while !j < n && line.[!j] >= '0' && line.[!j] <= '9' do incr j done;
    if !j < n && (line.[!j] = '.' || line.[!j] = ')')
       && !j + 1 < n && is_space line.[!j + 1] then
      let num = sub line !i (!j - !i) in
      Some (indent, num ^ ". ", trim_ws (sub line (!j + 1) (n - !j - 1)))
    else None
  end else None

let rec heading_of_line (line : string) : (int * string) option =
  let n = String.length line in
  if n = 0 || line.[0] <> '*' then None
  else begin
    let i = ref 0 in
    while !i < n && line.[!i] = '*' do incr i done;
    let stars = !i in
    if stars < 1 then None
    else if !i < n && not (is_space line.[!i]) then None
    else
      let rest = trim_ws (sub line !i (n - !i)) in
      if rest = "" then None
      else Some (stars, clean_heading rest)
  end

and clean_heading (title : string) : string =
  let t = trim_ws title in
  let strip_priority t =
    let t = trim_ws t in
    if String.length t >= 4 && t.[0] = '[' && t.[1] = '#' && t.[3] = ']' then
      trim_ws (sub t 4 (String.length t - 4))
    else t
  in
  let strip_todo t =
    let t = trim_ws t in
    match String.index_opt t ' ' with
    | Some sp ->
        let word = String.uppercase_ascii (sub t 0 sp) in
        let todo_words = [
          "TODO"; "DONE"; "DOING"; "WAITING"; "LATER"; "CANCELLED";
          "CANCELED"; "NEXT"; "STARTED"; "HOLD";
        ] in
        if List.mem word todo_words then
          let rest = trim_ws (sub t (sp + 1) (String.length t - sp - 1)) in
          if rest <> "" then rest else t
        else t
    | None -> t
  in
  let t = strip_priority (strip_todo (strip_priority t)) in
  let m = String.length t in
  let rec last_space i =
    if i < 0 then -1
    else if is_space t.[i] then i else last_space (i - 1)
  in
  let sp = last_space (m - 1) in
  let last_tok = sub t (sp + 1) (m - sp - 1) in
  if String.length last_tok >= 3 && last_tok.[0] = ':'
     && last_tok.[String.length last_tok - 1] = ':'
     && not (String.contains (sub last_tok 1 (String.length last_tok - 2)) ' ')
  then trim_ws (sub t 0 (max 0 sp))
  else t

(* ── 块解析 ── *)

let add_text_block ~org_path blocks (hlevel : int) (raw : string) =
  let rendered = render_inline ~org_path raw in
  let text = normalize_text rendered in
  if text <> "" then begin
    match only_inline_images text with
    | Some paths when paths <> [] ->
        List.iter (fun p ->
          blocks := (0, block_image_prefix ^ p ^ "\002") :: !blocks
        ) paths
    | _ -> blocks := (hlevel, text) :: !blocks
  end

let add_plain_block blocks (text : string) =
  let text = normalize_text text in
  if text <> "" then blocks := (0, text) :: !blocks

let build_paragraphs ~(org_path : string) (lines : string array)
    (start : int) (stop : int) : (int * string) list =
  let blocks = ref [] in
  let n = stop in
  let is_block_start idx =
    if idx >= n then true
    else
      let line = lines.(idx) in
      is_keyword_line line
      || is_comment_line line
      || is_planning_line line
      || is_drawer_start line
      || is_hr_line line
      || is_table_line line
      || parse_list_marker line <> None
      || block_begin_type line <> None
  in
  let add_simple_paragraphs inner_lines =
    let cur = ref [] in
    let flush () =
      match List.rev !cur with
      | [] -> ()
      | parts ->
          let text = List.fold_left smart_join "" parts in
          add_text_block ~org_path blocks 0 text;
          cur := []
    in
    List.iter (fun l ->
      let l = trim_ws l in
      if l = "" then flush () else cur := l :: !cur
    ) inner_lines;
    flush ()
  in
  let i = ref start in
  while !i < n do
    let line = lines.(!i) in
    if trim_ws line = "" then incr i
    else
      match block_begin_type line with
      | Some kind ->
          let rec find_end j =
            if j >= n then n
            else if block_end_matches lines.(j) kind then j
            else find_end (j + 1)
          in
          let end_idx = find_end (!i + 1) in
          let inner =
            if end_idx > !i + 1 then
              Array.to_list (Array.sub lines (!i + 1) (end_idx - !i - 1))
            else []
          in
          (match kind with
           | "comment" | "export" -> ()
           | "src" | "example" | "verse" ->
               List.iter (fun l ->
                 let t = normalize_text l in
                 if t <> "" then add_plain_block blocks t
               ) inner
           | "quote" | "center" ->
               add_simple_paragraphs inner
           | _ ->
               add_simple_paragraphs inner);
          i := if end_idx < n then end_idx + 1 else n
      | None ->
          if is_keyword_line line || is_comment_line line
             || is_planning_line line || is_hr_line line
          then incr i
          else if is_drawer_start line then begin
            let rec find_drawer_end j =
              if j >= n then n
              else if trim_ws lines.(j) = ":END:" then j
              else find_drawer_end (j + 1)
            in
            let e = find_drawer_end (!i + 1) in
            i := if e < n then e + 1 else n
          end else if is_table_line line then begin
            while !i < n && is_table_line lines.(!i) do
              let cells = split_table_row lines.(!i) in
              if not (is_table_separator_row cells) then begin
                let rendered =
                  List.map (fun c ->
                    normalize_text (render_inline ~org_path c)
                  ) cells
                in
                let row = String.concat "  " (List.filter (fun c -> c <> "") rendered) in
                add_plain_block blocks row
              end;
              incr i
            done
          end else
            match parse_list_marker line with
            | Some (indent, prefix, rest) ->
                let item = ref rest in
                incr i;
                let continue = ref true in
                while !i < n && !continue do
                  let next_line = lines.(!i) in
                  if trim_ws next_line = "" then continue := false
                  else if leading_spaces next_line > indent
                          && parse_list_marker next_line = None
                          && block_begin_type next_line = None
                          && not (is_keyword_line next_line)
                  then begin
                    item := smart_join !item (trim_ws next_line);
                    incr i
                  end else continue := false
                done;
                add_text_block ~org_path blocks 0 (prefix ^ !item)
            | None ->
                let parts = ref [trim_ws line] in
                incr i;
                while !i < n && not (is_block_start !i) do
                  parts := trim_ws lines.(!i) :: !parts;
                  incr i
                done;
                add_text_block ~org_path blocks 0
                  (List.fold_left smart_join "" (List.rev !parts))
  done;
  List.rev !blocks

(* ── 主解析 ── *)

let parse (path : string) : (document, string) result =
  try
    let ic = open_in_bin path in
    let raw =
      Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
        really_input_string ic (in_channel_length ic))
    in
    let text = decode_bytes raw in
    let lines = split_lines text in
    let n = Array.length lines in
    (* 元数据 #+TITLE / #+AUTHOR *)
    let meta_title = ref "" in
    let meta_author = ref "" in
    for idx = 0 to n - 1 do
      let line = lines.(idx) in
      let lline = ltrim_spaces line in
      let lower = String.lowercase_ascii lline in
      let value_after prefix_len =
        let rest = sub lline prefix_len (String.length lline - prefix_len) in
        collapse_spaces rest
      in
      if starts_with lower "#+title:" && !meta_title = "" then
        meta_title := value_after 8
      else if starts_with lower "#+author:" && !meta_author = "" then
        meta_author := value_after 9
    done;
    (* 扫描标题，跳过 #+BEGIN_... 块内部 *)
    let headings =
      let acc = ref [] in
      let block : string option ref = ref None in
      for idx = 0 to n - 1 do
        let line = lines.(idx) in
        (match !block with
         | Some kind ->
             if block_end_matches line kind then block := None
         | None ->
             (match block_begin_type line with
              | Some kind -> block := Some kind
              | None ->
                  (match heading_of_line line with
                   | Some (level, title) -> acc := (idx, level, title) :: !acc
                   | None -> ())))
      done;
      List.rev !acc
    in
    let base = Filename.basename path in
    let file_title =
      try Filename.chop_extension base with Invalid_argument _ -> base
    in
    let doc_title =
      if !meta_title <> "" then !meta_title
      else if file_title <> "" then file_title
      else "Unknown"
    in
    let doc_author =
      if !meta_author <> "" then !meta_author else "Unknown"
    in
    let chapters =
      if headings = [] then begin
        let paras = build_paragraphs ~org_path:path lines 0 n in
        if paras = [] then []
        else
          [{
            c_title = doc_title;
            c_paragraphs =
              List.map (fun (_, t) -> { p_text = t; p_tag = "p" }) paras;
            c_depth = 0;
            c_is_cover = false;
          }]
      end else begin
        let chapters = ref [] in
        let first_idx = match headings with (i, _, _) :: _ -> i | [] -> n in
        if first_idx > 0 then begin
          let front = build_paragraphs ~org_path:path lines 0 first_idx in
          if front <> [] then begin
            chapters := {
              c_title = doc_title;
              c_paragraphs =
                List.map (fun (_, t) -> { p_text = t; p_tag = "p" }) front;
              c_depth = 0;
              c_is_cover = false;
            } :: !chapters
          end
        end;
        let arr = Array.of_list headings in
        let hn = Array.length arr in
        for j = 0 to hn - 1 do
          let (idx, level, title) = arr.(j) in
          let stop =
            if j + 1 < hn then let (ni, _, _) = arr.(j + 1) in ni else n
          in
          let content =
            build_paragraphs ~org_path:path lines (idx + 1) stop
          in
          let title_paras =
            let t = normalize_text title in
            if t = "" then []
            else [{ p_text = t; p_tag = "h" }]
          in
          let body_paras =
            List.map (fun (_, t) -> { p_text = t; p_tag = "p" }) content
          in
          let paras = title_paras @ body_paras in
          if paras <> [] then begin
            let chapter_title =
              let t = sanitize_plain_title title in
              if t = "" then doc_title else truncate_utf8_chars t 80
            in
            chapters := {
              c_title = chapter_title;
              c_paragraphs = paras;
              c_depth = max 0 (min 5 (level - 1));
              c_is_cover = false;
            } :: !chapters
          end
        done;
        List.rev !chapters
      end
    in
    if chapters = [] then Error "Org document contains no readable text"
    else begin
      let total_chars =
        List.fold_left (fun acc ch ->
          List.fold_left (fun a p -> a + String.length p.p_text) acc
            ch.c_paragraphs
        ) 0 chapters
      in
      Ok {
        title = doc_title;
        author = doc_author;
        chapters;
        total_chars;
        cover_image = None;
      }
    end
  with exn -> Error (Printexc.to_string exn)
