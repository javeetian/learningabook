(** HTML / XHTML 解析器。 *)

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

let find_sub_from (hay : string) ?(start = 0) ?(ci = false) (needle : string)
    : int option =
  let n = String.length hay and m = String.length needle in
  if m = 0 then Some (max 0 start)
  else begin
    let eq_at i =
      let rec loop j =
        if j >= m then true
        else
          let a = if ci then Char.lowercase_ascii hay.[i + j] else hay.[i + j] in
          let b = if ci then Char.lowercase_ascii needle.[j] else needle.[j] in
          if a = b then loop (j + 1) else false
      in
      loop 0
    in
    let rec loop i =
      if i + m > n then None
      else if eq_at i then Some i
      else loop (i + 1)
    in
    let start = max 0 start in
    if start >= n then None else loop start
  end

let find_sub_ci hay needle = find_sub_from hay ~ci:true needle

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

let utf8_char_length c =
  if c < 0x80 then 1
  else if c < 0xE0 then 2
  else if c < 0xF0 then 3
  else 4

let truncate_utf8_chars (s : string) (max_chars : int) : string =
  let n = String.length s in
  let i = ref 0 and count = ref 0 in
  while !i < n && !count < max_chars do
    let len = utf8_char_length (Char.code s.[!i]) in
    i := min n (!i + max 1 len);
    incr count
  done;
  if !i >= n then s else String.sub s 0 !i ^ "…"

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

let temp_image_file (bytes : string) (ext : string) : string option =
  try
    let path =
      Filename.concat (Filename.get_temp_dir_name ())
        ("learningabook_img_" ^ Digest.to_hex (Digest.string bytes) ^ ext)
    in
    if not (Sys.file_exists path) then begin
      let oc = open_out_bin path in
      output_string oc bytes;
      close_out oc
    end;
    Some path
  with _ -> None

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

let normalize_html_text (s : string) : string =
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

let parse_dec_int (s : string) : int option =
  let s = String.trim s in
  let n = String.length s in
  if n = 0 then None
  else begin
    let v = ref 0 and ok = ref true in
    for i = 0 to n - 1 do
      let c = s.[i] in
      if c < '0' || c > '9' then ok := false
      else v := !v * 10 + (Char.code c - 48)
    done;
    if !ok then Some !v else None
  end

let parse_hex_int (s : string) : int option =
  let s = String.trim s in
  if s = "" then None
  else begin
    let v = ref 0 and ok = ref true in
    for i = 0 to String.length s - 1 do
      let c = Char.lowercase_ascii s.[i] in
      let d =
        if c >= '0' && c <= '9' then Char.code c - 48
        else if c >= 'a' && c <= 'f' then Char.code c - 97 + 10
        else -1
      in
      if d < 0 then ok := false else v := (!v lsl 4) lor d
    done;
    if !ok then Some !v else None
  end

let hex_value c =
  if c >= '0' && c <= '9' then Char.code c - 48
  else if c >= 'a' && c <= 'f' then Char.code c - 97 + 10
  else if c >= 'A' && c <= 'F' then Char.code c - 65 + 10
  else -1

(* ── 编码识别 ── *)

let codepage_of_name (name : string) : int option =
  let s = String.lowercase_ascii (String.trim name) in
  match s with
  | "utf-8" | "utf8" -> Some 65001
  | "gbk" | "gb2312" | "gb_2312-80" | "x-gbk" | "cp936" | "ms936" -> Some 936
  | "gb18030" -> Some 54936
  | "big5" | "big5-hkscs" | "cp950" -> Some 950
  | "shift_jis" | "shift-jis" | "sjis" | "cp932" | "windows-31j" -> Some 932
  | "euc-kr" | "ks_c_5601-1987" | "cp949" -> Some 949
  | "windows-1250" | "cp1250" -> Some 1250
  | "windows-1251" | "cp1251" -> Some 1251
  | "windows-1252" | "cp1252" | "iso-8859-1" | "latin1" -> Some 1252
  | "windows-1253" | "cp1253" -> Some 1253
  | "windows-1254" | "cp1254" -> Some 1254
  | "windows-1255" | "cp1255" -> Some 1255
  | "windows-1256" | "cp1256" -> Some 1256
  | "windows-1257" | "cp1257" -> Some 1257
  | "windows-1258" | "cp1258" -> Some 1258
  | "koi8-r" -> Some 20866
  | "iso-8859-2" -> Some 28592
  | "iso-8859-15" -> Some 28605
  | _ ->
      if starts_with s "windows-" || starts_with s "cp" then
        let digits =
          let i = ref 0 in
          while !i < String.length s && (s.[!i] < '0' || s.[!i] > '9') do incr i done;
          String.sub s !i (String.length s - !i)
        in
        parse_dec_int digits
      else None

let detect_codepage (s : string) : [ `Utf8 | `Utf16le | `Utf16be | `Codepage of int ] =
  let n = String.length s in
  if n >= 3 && s.[0] = '\xef' && s.[1] = '\xbb' && s.[2] = '\xbf' then `Utf8
  else if n >= 2 && s.[0] = '\xff' && s.[1] = '\xfe' then `Utf16le
  else if n >= 2 && s.[0] = '\xfe' && s.[1] = '\xff' then `Utf16be
  else begin
    let sample = String.lowercase_ascii (sub s 0 (min n 8192)) in
    let found = ref None in
    let pos = ref 0 in
    while !found = None do
      match find_sub_from sample ~start:!pos "charset" with
      | None -> pos := String.length sample
      | Some p ->
          (match String.index_from_opt sample (p + 7) '=' with
           | None -> pos := String.length sample
           | Some eq ->
               let i = ref (eq + 1) in
               while !i < String.length sample && is_space sample.[!i] do incr i done;
               let token =
                 if !i < String.length sample
                    && (sample.[!i] = '"' || sample.[!i] = '\'') then begin
                   let q = sample.[!i] in
                   incr i;
                   let st = !i in
                   while !i < String.length sample && sample.[!i] <> q do incr i done;
                   String.sub sample st (!i - st)
                 end else begin
                   let st = !i in
                   while !i < String.length sample
                         && not (is_space sample.[!i])
                         && sample.[!i] <> '"' && sample.[!i] <> '\''
                         && sample.[!i] <> ';' && sample.[!i] <> '>'
                         && sample.[!i] <> '/' do
                     incr i
                   done;
                   String.sub sample st (!i - st)
                 end
               in
               found := codepage_of_name token;
               pos := eq + 1)
    done;
    match !found with
    | Some 65001 -> `Utf8
    | Some cp -> `Codepage cp
    | None ->
        (* 无 meta：尝试 UTF-8 合法性，否则按 Windows-1252 *)
        let valid_utf8 =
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
        in
        if valid_utf8 then `Utf8 else `Codepage 1252
  end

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
  match detect_codepage raw with
  | `Utf8 ->
      let n = String.length raw in
      if n >= 3 && raw.[0] = '\xef' && raw.[1] = '\xbb' && raw.[2] = '\xbf' then
        sub raw 3 (n - 3)
      else raw
  | `Utf16le -> decode_utf16 ~big_endian:false raw
  | `Utf16be -> decode_utf16 ~big_endian:true raw
  | `Codepage cp -> Html_encoding.decode_bytes cp raw

(* ── HTML 实体与标签 ── *)

let parse_entity (html : string) (i : int) (limit : int) : (string * int) option =
  if i >= limit || html.[i] <> '&' then None
  else
    let max_end = min limit (i + 12) in
    let rec find_semi j =
      if j >= max_end then None
      else if html.[j] = ';' then Some j
      else find_semi (j + 1)
    in
    match find_semi (i + 1) with
    | None -> None
    | Some semi ->
        let token = String.sub html (i + 1) (semi - i - 1) in
        let next = semi + 1 in
        if token = "" then None
        else if token.[0] = '#' then begin
          let cp_opt =
            let body = String.sub token 1 (String.length token - 1) in
            if String.length body > 1 && (body.[0] = 'x' || body.[0] = 'X') then
              parse_hex_int (String.sub body 1 (String.length body - 1))
            else parse_dec_int body
          in
          match cp_opt with
          | Some cp when cp = 9 || cp = 10 || cp = 13 || cp = 32 || cp = 0xa0 ->
              Some (" ", next)
          | Some cp ->
              let b = Buffer.create 4 in
              utf8_add b cp;
              Some (Buffer.contents b, next)
          | None -> None
        end else begin
          let decoded =
            match String.lowercase_ascii token with
            | "amp" -> Some "&"
            | "lt" -> Some "<"
            | "gt" -> Some ">"
            | "quot" -> Some "\""
            | "apos" -> Some "'"
            | "nbsp" -> Some " "
            | "mdash" -> Some "—"
            | "ndash" -> Some "–"
            | "hellip" -> Some "…"
            | "ldquo" -> Some "“"
            | "rdquo" -> Some "”"
            | "lsquo" -> Some "‘"
            | "rsquo" -> Some "’"
            | "laquo" -> Some "«"
            | "raquo" -> Some "»"
            | "middot" -> Some "·"
            | "bull" -> Some "•"
            | "copy" -> Some "©"
            | "reg" -> Some "®"
            | "trade" -> Some "™"
            | "times" -> Some "×"
            | "divide" -> Some "÷"
            | "deg" -> Some "°"
            | "plusmn" -> Some "±"
            | "euro" -> Some "€"
            | "pound" -> Some "£"
            | "yen" -> Some "¥"
            | "sect" -> Some "§"
            | "para" -> Some "¶"
            | "ensp" | "emsp" | "thinsp" -> Some " "
            | _ -> None
          in
          match decoded with Some s -> Some (s, next) | None -> None
        end

let decode_entities (s : string) : string =
  let n = String.length s in
  let buf = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    if s.[!i] = '&' then begin
      match parse_entity s !i n with
      | Some (text, next) ->
          Buffer.add_string buf text;
          i := next
      | None ->
          Buffer.add_char buf '&';
          incr i
    end else begin
      Buffer.add_char buf s.[!i];
      incr i
    end
  done;
  Buffer.contents buf

type html_tag = {
  h_close : bool;
  h_name : string;
  h_attrs : (string * string) list;
  h_self_closing : bool;
  h_next : int;
}

let parse_tag_at (html : string) (i : int) : html_tag option =
  let n = String.length html in
  if i < 0 || i >= n || html.[i] <> '<' then None
  else begin
    let j = ref (i + 1) in
    let is_close =
      if !j < n && html.[!j] = '/' then (incr j; true) else false
    in
    while !j < n && is_space html.[!j] do incr j done;
    let name_start = !j in
    while !j < n
          && (not (is_space html.[!j]))
          && html.[!j] <> '>' && html.[!j] <> '/' do
      incr j
    done;
    let name = String.lowercase_ascii (sub html name_start (!j - name_start)) in
    if name = "" then None
    else begin
      let attrs = ref [] and self_closing = ref false and stop = ref false in
      while !j < n && not !stop do
        while !j < n && is_space html.[!j] do incr j done;
        if !j >= n then stop := true
        else if html.[!j] = '>' then (incr j; stop := true)
        else if html.[!j] = '/' then (self_closing := true; incr j)
        else begin
          let a_start = !j in
          while !j < n
                && (not (is_space html.[!j]))
                && html.[!j] <> '=' && html.[!j] <> '>'
                && html.[!j] <> '/' do
            incr j
          done;
          let aname =
            String.lowercase_ascii (sub html a_start (!j - a_start))
          in
          if aname = "" then incr j
          else begin
            while !j < n && is_space html.[!j] do incr j done;
            let value =
              if !j < n && html.[!j] = '=' then begin
                incr j;
                while !j < n && is_space html.[!j] do incr j done;
                if !j < n && (html.[!j] = '"' || html.[!j] = '\'') then begin
                  let q = html.[!j] in
                  incr j;
                  let vs = !j in
                  while !j < n && html.[!j] <> q do incr j done;
                  let v = sub html vs (!j - vs) in
                  if !j < n then incr j;
                  v
                end else begin
                  let vs = !j in
                  while !j < n && not (is_space html.[!j]) && html.[!j] <> '>' do
                    incr j
                  done;
                  sub html vs (!j - vs)
                end
              end else ""
            in
            attrs := (aname, decode_entities value) :: !attrs
          end
        end
      done;
      Some { h_close = is_close; h_name = name; h_attrs = List.rev !attrs;
             h_self_closing = !self_closing; h_next = !j }
    end
  end

let attr_opt attrs name = List.assoc_opt name attrs

(* ── 图片解析 ── *)

let base64_value c =
  if c >= 'A' && c <= 'Z' then Char.code c - 65
  else if c >= 'a' && c <= 'z' then Char.code c - 97 + 26
  else if c >= '0' && c <= '9' then Char.code c - 48 + 52
  else if c = '+' then 62
  else if c = '/' then 63
  else -1

let base64_decode (s : string) : string =
  let buf = Buffer.create (String.length s * 3 / 4 + 4) in
  let acc = ref 0 and bits = ref 0 and done_ = ref false in
  String.iter (fun c ->
    if not !done_ then begin
      if c = '=' then done_ := true
      else begin
        let v = base64_value c in
        if v >= 0 then begin
          acc := ((!acc lsl 6) lor v) land 0xffffff;
          bits := !bits + 6;
          if !bits >= 8 then begin
            bits := !bits - 8;
            Buffer.add_char buf (Char.chr ((!acc lsr !bits) land 0xff))
          end
        end
      end
    end
  ) s;
  Buffer.contents buf

let image_ext_of_bytes (s : string) : string option =
  let n = String.length s in
  if n >= 3 && Char.code s.[0] = 0xff && Char.code s.[1] = 0xd8
     && Char.code s.[2] = 0xff then Some ".jpg"
  else if n >= 8 && String.sub s 0 8 = "\137PNG\r\n\026\n" then Some ".png"
  else if n >= 6 && (String.sub s 0 6 = "GIF87a" || String.sub s 0 6 = "GIF89a") then
    Some ".gif"
  else if n >= 2 && String.sub s 0 2 = "BM" then Some ".bmp"
  else if n >= 12 && String.sub s 0 4 = "RIFF" && String.sub s 8 4 = "WEBP" then
    Some ".webp"
  else None

let ext_of_mime (mime : string) : string option =
  match String.lowercase_ascii (String.trim mime) with
  | "image/jpeg" | "image/jpg" -> Some ".jpg"
  | "image/png" -> Some ".png"
  | "image/gif" -> Some ".gif"
  | "image/bmp" -> Some ".bmp"
  | "image/webp" -> Some ".webp"
  | _ -> None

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

let resolve_image_src ~(html_path : string) (src : string) : string option =
  let src = String.trim src in
  if src = "" then None
  else begin
    let lower = String.lowercase_ascii src in
    if starts_with lower "http://" || starts_with lower "https://"
       || starts_with lower "//" || starts_with lower "javascript:"
       || starts_with lower "mailto:" then None
    else if starts_with lower "data:" then begin
      match String.index_from_opt src 5 ',' with
      | None -> None
      | Some comma ->
          let meta = sub src 5 (comma - 5) in
          let payload = sub src (comma + 1) (String.length src - comma - 1) in
          let is_b64 =
            match find_sub_from (String.lowercase_ascii meta) ~ci:true "base64" with
            | Some _ -> true
            | None -> false
          in
          let bytes =
            if is_b64 then base64_decode payload
            else percent_decode payload
          in
          if bytes = "" then None
          else begin
            let mime = match String.index_opt meta ';' with
              | Some p -> sub meta 0 p
              | None -> meta
            in
            let ext =
              match image_ext_of_bytes bytes with
              | Some e -> Some e
              | None -> ext_of_mime mime
            in
            match ext with
            | Some ext -> temp_image_file bytes ext
            | None -> None
          end
    end else begin
      let cut =
        let rec loop i =
          if i >= String.length src then i
          else match src.[i] with '?' | '#' -> i | _ -> loop (i + 1)
        in
        loop 0
      in
      let raw = percent_decode (sub src 0 cut) in
      let raw = String.map (fun c -> if c = '\\' then '/' else c) raw in
      let raw =
        if starts_with (String.lowercase_ascii raw) "file://" then
          sub raw 7 (String.length raw - 7)
        else raw
      in
      let path =
        if Filename.is_relative raw then
          Filename.concat (Filename.dirname html_path) raw
        else raw
      in
      if Sys.file_exists path && not (Sys.is_directory path) then Some path
      else None
    end
  end

(* ── 元数据提取 ── *)

let extract_html_title (html : string) : string =
  let find_tag_inner tag =
    let open_pat = "<" ^ tag in
    let close_pat = "</" ^ tag in
    match find_sub_ci html open_pat with
    | None -> None
    | Some p ->
        let after = p + String.length open_pat in
        let valid_open =
          after >= String.length html
          || is_space html.[after] || html.[after] = '>'
        in
        if not valid_open then None
        else
          (match String.index_from_opt html p '>' with
           | None -> None
           | Some gt ->
               (match find_sub_from html ~start:(gt + 1) ~ci:true close_pat with
                | None -> None
                | Some c ->
                    let inner = sub html (gt + 1) (c - gt - 1) in
                    let buf = Buffer.create (String.length inner) in
                    let i = ref 0 and n = String.length inner in
                    while !i < n do
                      if inner.[!i] = '<' then begin
                        match String.index_from_opt inner !i '>' with
                        | Some e -> i := e + 1
                        | None -> i := n
                      end else if inner.[!i] = '&' then begin
                        match parse_entity inner !i n with
                        | Some (text, next) ->
                            Buffer.add_string buf text;
                            i := next
                        | None ->
                            Buffer.add_char buf '&';
                            incr i
                      end else begin
                        Buffer.add_char buf inner.[!i];
                        incr i
                      end
                    done;
                    let t = collapse_spaces (Buffer.contents buf) in
                    if t = "" then None else Some t))
  in
  match find_tag_inner "title" with
  | Some t -> t
  | None ->
      (match find_tag_inner "h1" with
       | Some t -> t
       | None -> "")

let extract_meta_author (html : string) : string =
  let author = ref "" in
  let n = String.length html in
  let pos = ref 0 in
  while !pos < n && !author = "" do
    match find_sub_from html ~start:!pos ~ci:true "<meta" with
    | None -> pos := n
    | Some p ->
        (match parse_tag_at html p with
         | Some tag when (not tag.h_close) && tag.h_name = "meta" ->
             let name =
               match attr_opt tag.h_attrs "name" with
               | Some v -> String.lowercase_ascii (String.trim v)
               | None -> ""
             in
             let prop =
               match attr_opt tag.h_attrs "property" with
               | Some v -> String.lowercase_ascii (String.trim v)
               | None -> ""
             in
             let is_author =
               name = "author" || name = "dc.creator" || name = "citation_author"
               || prop = "article:author" || prop = "og:article:author"
             in
             if is_author then begin
               match attr_opt tag.h_attrs "content" with
               | Some c ->
                   let c = collapse_spaces c in
                   if c <> "" then author := c
               | None -> ()
             end;
             pos := max (p + 1) tag.h_next
         | _ -> pos := p + 5)
  done;
  !author

(* ── 正文解析 ── *)

let is_heading_tag = function
  | "h1" -> Some 1
  | "h2" -> Some 2
  | "h3" -> Some 3
  | "h4" -> Some 4
  | "h5" -> Some 5
  | "h6" -> Some 6
  | _ -> None

let is_block_tag = function
  | "p" | "div" | "blockquote" | "li" | "ul" | "ol" | "dl" | "dt" | "dd"
  | "tr" | "td" | "th" | "table" | "h1" | "h2" | "h3" | "h4" | "h5" | "h6"
  | "section" | "article" | "header" | "footer" | "pre" | "hr" | "br"
  | "center" | "figure" | "figcaption" | "aside" | "nav" | "main"
  | "address" -> true
  | _ -> false

let skip_content_tags = [
  "head"; "script"; "style"; "noscript"; "template"; "svg"; "canvas"; "iframe";
  "object"; "embed"; "title";
]

let parse (path : string) : (document, string) result =
  try
    let ic = open_in_bin path in
    let raw =
      Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
        really_input_string ic (in_channel_length ic))
    in
    let html = decode_bytes raw in
    let n = String.length html in
    (* 元数据 *)
    let extracted_title = extract_html_title html in
    let meta_author = extract_meta_author html in
    let base = Filename.basename path in
    let file_title =
      try Filename.chop_extension base with Invalid_argument _ -> base
    in
    let doc_title =
      if extracted_title <> "" then extracted_title
      else if file_title <> "" then file_title
      else "Unknown"
    in
    let doc_author = if meta_author <> "" then meta_author else "Unknown" in
    (* 正文解析 *)
    let blocks : (int * string) list ref = ref [] in
    let par_buf = Buffer.create 512 in
    let cur_heading = ref 0 in
    let last_space = ref true in
    let skip_tag : string option ref = ref None in
    let table_depth = ref 0 in
    let table_cells : string list ref = ref [] in
    let cell_parts : string list ref = ref [] in
    let flush_buf_to_target () =
      let raw_text = Buffer.contents par_buf in
      Buffer.clear par_buf;
      last_space := true;
      let text = normalize_html_text raw_text in
      if text <> "" then Some text else None
    in
    let emit_text ~(hlevel : int) (text : string) =
      match only_inline_images text with
      | Some paths when paths <> [] ->
          List.iter (fun p ->
            blocks := (0, block_image_prefix ^ p ^ "\002") :: !blocks
          ) paths
      | _ -> blocks := (hlevel, text) :: !blocks
    in
    let flush_block () =
      match flush_buf_to_target () with
      | None -> cur_heading := 0
      | Some text ->
          let h = !cur_heading in
          cur_heading := 0;
          if !table_depth > 0 then
            cell_parts := text :: !cell_parts
          else
            emit_text ~hlevel:h text
    in
    let add_space () =
      if Buffer.length par_buf > 0 && not !last_space then begin
        Buffer.add_char par_buf ' ';
        last_space := true
      end
    in
    let add_string_no_space s =
      if s <> "" then begin
        Buffer.add_string par_buf s;
        last_space := false
      end
    in
    let add_text_range start_pos stop_pos =
      let i = ref start_pos in
      while !i < stop_pos do
        let c = html.[!i] in
        if c = '&' then begin
          match parse_entity html !i stop_pos with
          | Some (text, next) ->
              if text = " " then add_space () else add_string_no_space text;
              i := next
          | None ->
              add_string_no_space "&";
              incr i
        end else if is_space c then begin
          add_space ();
          incr i
        end else begin
          Buffer.add_char par_buf c;
          last_space := false;
          incr i
        end
      done
    in
    let i = ref 0 in
    while !i < n do
      match String.index_from_opt html !i '<' with
      | None ->
          if !skip_tag = None then add_text_range !i n;
          i := n
      | Some lt ->
          if lt > !i && !skip_tag = None then add_text_range !i lt;
          if lt + 4 <= n && String.sub html lt 4 = "<!--" then begin
            (match find_sub_from html ~start:(lt + 4) "-->" with
             | Some e -> i := e + 3
             | None -> i := n)
          end else if lt + 2 <= n && (html.[lt + 1] = '!' || html.[lt + 1] = '?') then begin
            (match String.index_from_opt html (lt + 2) '>' with
             | Some gt -> i := gt + 1
             | None -> i := n)
          end else begin
            match parse_tag_at html lt with
            | None ->
                if !skip_tag = None then add_string_no_space "<";
                i := lt + 1
            | Some tag ->
                i := tag.h_next;
                (match !skip_tag with
                 | Some skipped ->
                     if tag.h_close && tag.h_name = skipped then skip_tag := None
                 | None ->
                     if (not tag.h_close)
                        && List.mem tag.h_name skip_content_tags
                        && not tag.h_self_closing
                     then skip_tag := Some tag.h_name
                     else if tag.h_name = "img" then begin
                       if not tag.h_close then begin
                         match attr_opt tag.h_attrs "src" with
                         | Some src ->
                             (match resolve_image_src ~html_path:path src with
                              | Some img_path ->
                                  Buffer.add_string par_buf
                                    (inline_image_prefix ^ img_path ^ "\002");
                                  last_space := false
                              | None -> ())
                         | None -> ()
                       end
                     end else if tag.h_name = "br" then begin
                       if !table_depth = 0 then add_space ()
                     end else if tag.h_name = "table" then begin
                       if tag.h_close then begin
                         flush_block ();
                         if !table_depth > 0 then decr table_depth;
                         if !table_depth = 0 then begin
                           table_cells := [];
                           cell_parts := []
                         end
                       end else begin
                         flush_block ();
                         incr table_depth;
                         if !table_depth = 1 then begin
                           table_cells := [];
                           cell_parts := []
                         end
                       end
                     end else if tag.h_name = "tr" then begin
                       if !table_depth > 0 then begin
                         if tag.h_close then begin
                           flush_block ();
                           let pending = String.concat " " (List.rev !cell_parts) in
                           if pending <> "" then table_cells := pending :: !table_cells;
                           cell_parts := [];
                           let cells = List.rev !table_cells |> List.filter (fun c -> c <> "") in
                           if cells <> [] then
                             blocks := (0, String.concat "  " cells) :: !blocks;
                           table_cells := []
                         end else begin
                           flush_block ();
                           table_cells := [];
                           cell_parts := []
                         end
                       end
                     end else if tag.h_name = "td" || tag.h_name = "th" then begin
                       if !table_depth > 0 && tag.h_close then begin
                         flush_block ();
                         let pending = String.concat " " (List.rev !cell_parts) in
                         if pending <> "" then table_cells := pending :: !table_cells;
                         cell_parts := []
                       end else if !table_depth > 0 then
                         flush_block ()
                     end else if tag.h_name = "hr" then begin
                       flush_block ()
                     end else if is_block_tag tag.h_name then begin
                       flush_block ();
                       if not tag.h_close then begin
                         match is_heading_tag tag.h_name with
                         | Some level -> cur_heading := level
                         | None -> cur_heading := 0
                       end
                     end else ())
          end
    done;
    flush_block ();
    (* 收尾未闭合表格 *)
    if !table_depth > 0 then begin
      let pending = String.concat " " (List.rev !cell_parts) in
      if pending <> "" then table_cells := pending :: !table_cells;
      let cells = List.rev !table_cells |> List.filter (fun c -> c <> "") in
      if cells <> [] then blocks := (0, String.concat "  " cells) :: !blocks
    end;
    let ordered_blocks = List.rev !blocks in
    let has_heading =
      List.exists (fun (h, _) -> h > 0) ordered_blocks
    in
    let chapters =
      if ordered_blocks = [] then []
      else if not has_heading then
        [{
          c_title = doc_title;
          c_paragraphs =
            List.map (fun (_, t) -> { p_text = t; p_tag = "p" }) ordered_blocks;
          c_depth = 0;
          c_is_cover = false;
        }]
      else begin
        let chapters = ref [] in
        let cur_title = ref doc_title in
        let cur_depth = ref 0 in
        let cur_paras = ref [] in
        let flush_chapter () =
          if !cur_paras <> [] then begin
            let title =
              let t = sanitize_plain_title !cur_title in
              if t = "" then doc_title else truncate_utf8_chars t 80
            in
            chapters := {
              c_title = title;
              c_paragraphs = List.rev !cur_paras;
              c_depth = max 0 !cur_depth;
              c_is_cover = false;
            } :: !chapters;
            cur_paras := []
          end
        in
        List.iter (fun (hlevel, text) ->
          let p_tag = if hlevel > 0 then "h" else "p" in
          let para = { p_text = text; p_tag } in
          if hlevel > 0 then begin
            flush_chapter ();
            cur_title := sanitize_plain_title text;
            cur_depth := max 0 (hlevel - 1);
            cur_paras := [para]
          end else
            cur_paras := para :: !cur_paras
        ) ordered_blocks;
        flush_chapter ();
        List.rev !chapters
      end
    in
    if chapters = [] then Error "HTML document contains no readable text"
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
