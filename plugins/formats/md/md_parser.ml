(** Markdown（MD）解析器。 *)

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
  let s = ltrim_spaces s in
  if s = "" then false else
  let cp, _ = utf8_decode_at s 0 in
  is_cjk_cp cp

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

let parse_entity (s : string) (i : int) (limit : int) : (string * int) option =
  if i >= limit || s.[i] <> '&' then None
  else
    let max_end = min limit (i + 12) in
    let rec find_semi j =
      if j >= max_end then None
      else if s.[j] = ';' then Some j
      else find_semi (j + 1)
    in
    match find_semi (i + 1) with
    | None -> None
    | Some semi ->
        let token = String.sub s (i + 1) (semi - i - 1) in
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
            | "copy" -> Some "©"
            | "reg" -> Some "®"
            | "trade" -> Some "™"
            | "times" -> Some "×"
            | "deg" -> Some "°"
            | "euro" -> Some "€"
            | "pound" -> Some "£"
            | "yen" -> Some "¥"
            | _ -> None
          in
          match decoded with Some t -> Some (t, next) | None -> None
        end

(* ── UTF-8 / UTF-16 解码 ── *)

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

let resolve_image_src ~(md_path : string) (src : string) : string option =
  let src = trim_ws src in
  if src = "" then None
  else begin
    let lower = String.lowercase_ascii src in
    if starts_with lower "http://" || starts_with lower "https://"
       || starts_with lower "//" || starts_with lower "ftp://" then None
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
          let bytes = if is_b64 then base64_decode payload else percent_decode payload in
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
            match ext with Some ext -> temp_image_file bytes ext | None -> None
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
          Filename.concat (Filename.dirname md_path) raw
        else raw
      in
      if Sys.file_exists path && not (Sys.is_directory path) then Some path
      else None
    end
  end

(* ── 行内 Markdown 解析 ── *)

type refs = (string, string) Hashtbl.t

let normalize_ref_id (s : string) : string =
  String.lowercase_ascii (collapse_spaces s)

let parse_link_dest (inside : string) : string =
  let inside = trim_ws inside in
  if inside = "" then ""
  else if inside.[0] = '<' then begin
    match String.index_opt inside '>' with
    | Some gt -> sub inside 1 (gt - 1)
    | None -> inside
  end else begin
    let n = String.length inside in
    let i = ref 0 in
    while !i < n && not (is_space inside.[!i]) do incr i done;
    sub inside 0 !i
  end

let find_matching_bracket (s : string) (open_pos : int) : int option =
  let n = String.length s in
  if open_pos < 0 || open_pos >= n || s.[open_pos] <> '[' then None
  else begin
    let depth = ref 1 in
    let i = ref (open_pos + 1) in
    let result = ref None in
    while !i < n && !result = None do
      let c = s.[!i] in
      if c = '\\' then i := !i + 2
      else if c = '`' then begin
        let run = ref 0 in
        while !i < n && s.[!i] = '`' do incr run; incr i done;
        let closing = ref None in
        let j = ref !i in
        while !j < n && !closing = None do
          if s.[!j] = '`' then begin
            let r = ref 0 in
            while !j + !r < n && s.[!j + !r] = '`' do incr r done;
            if !r = !run then closing := Some (!j + !r)
            else j := !j + !r
          end else incr j
        done;
        (match !closing with Some e -> i := e | None -> ())
      end else if c = '[' then (incr depth; incr i)
      else if c = ']' then begin
        decr depth;
        if !depth = 0 then result := Some !i;
        incr i
      end else incr i
    done;
    !result
  end

let find_matching_paren (s : string) (open_pos : int) : int option =
  let n = String.length s in
  if open_pos < 0 || open_pos >= n || s.[open_pos] <> '(' then None
  else begin
    let depth = ref 1 in
    let i = ref (open_pos + 1) in
    let result = ref None in
    while !i < n && !result = None do
      let c = s.[!i] in
      if c = '\\' then i := !i + 2
      else if c = '<' && !i + 1 < n then begin
        match String.index_from_opt s !i '>' with
        | Some gt -> i := gt + 1
        | None -> incr i
      end else if c = '(' then (incr depth; incr i)
      else if c = ')' then begin
        decr depth;
        if !depth = 0 then result := Some !i;
        incr i
      end else incr i
    done;
    !result
  end

let rec render_inline ~(refs : refs) ~(md_path : string) (s : string) : string =
  let n = String.length s in
  let buf = Buffer.create (String.length s) in
  let i = ref 0 in
  let resolve url =
    match resolve_image_src ~md_path url with
    | Some p -> Some p
    | None -> None
  in
  let parse_image_at pos =
    (* pos 指向 '!'，下一个字符为 '[' *)
    if pos + 1 >= n || s.[pos + 1] <> '[' then None
    else
      match find_matching_bracket s (pos + 1) with
      | None -> None
      | Some close ->
          let alt = sub s (pos + 2) (close - pos - 2) in
          let after = close + 1 in
          if after < n && s.[after] = '(' then begin
            match find_matching_paren s after with
            | None -> None
            | Some pclose ->
                let inside = sub s (after + 1) (pclose - after - 1) in
                let url = parse_link_dest inside in
                Some (alt, url, pclose + 1)
          end else if after < n && s.[after] = '[' then begin
            match String.index_from_opt s (after + 1) ']' with
            | None -> None
            | Some rclose ->
                let rid = sub s (after + 1) (rclose - after - 1) in
                let rid = if trim_ws rid = "" then alt else rid in
                let url =
                  match Hashtbl.find_opt refs (normalize_ref_id rid) with
                  | Some u -> u
                  | None -> ""
                in
                Some (alt, url, rclose + 1)
          end else None
  in
  let parse_link_at pos =
    (* pos 指向 '[' *)
    match find_matching_bracket s pos with
    | None -> None
    | Some close ->
        let label = sub s (pos + 1) (close - pos - 1) in
        let after = close + 1 in
        if after < n && s.[after] = '(' then begin
          match find_matching_paren s after with
          | None -> None
          | Some pclose ->
              Some (label, pclose + 1)
        end else if after < n && s.[after] = '[' then begin
          match String.index_from_opt s (after + 1) ']' with
          | None -> None
          | Some rclose -> Some (label, rclose + 1)
        end else
          (* 快捷引用 [label] *)
          (match Hashtbl.find_opt refs (normalize_ref_id label) with
           | Some _ -> Some (label, after)
           | None -> None)
  in
  while !i < n do
    let c = s.[!i] in
    if c = '\\' && !i + 1 < n then begin
      Buffer.add_char buf s.[!i + 1];
      i := !i + 2
    end else if c = '`' then begin
      let run = ref 0 in
      while !i + !run < n && s.[!i + !run] = '`' do incr run done;
      let start_content = !i + !run in
      let closing = ref None in
      let j = ref start_content in
      while !j < n && !closing = None do
        if s.[!j] = '`' then begin
          let r = ref 0 in
          while !j + !r < n && s.[!j + !r] = '`' do incr r done;
          if !r = !run then closing := Some !j
          else j := !j + !r
        end else incr j
      done;
      match !closing with
      | Some close_pos ->
          let content = sub s start_content (close_pos - start_content) in
          let content =
            if String.length content >= 2
               && content.[0] = ' ' && content.[String.length content - 1] = ' '
            then String.sub content 1 (String.length content - 2)
            else content
          in
          Buffer.add_string buf content;
          i := close_pos + !run
      | None ->
          Buffer.add_substring buf s !i !run;
          i := !i + !run
    end else if c = '!' && !i + 1 < n && s.[!i + 1] = '[' then begin
      match parse_image_at !i with
      | Some (alt, url, next) ->
          (match resolve url with
           | Some img_path ->
               Buffer.add_string buf (inline_image_prefix ^ img_path ^ "\002")
           | None ->
               if alt <> "" then Buffer.add_string buf (render_inline ~refs ~md_path alt));
          i := next
      | None ->
          Buffer.add_char buf '!';
          incr i
    end else if c = '[' then begin
      match parse_link_at !i with
      | Some (label, next) ->
          Buffer.add_string buf (render_inline ~refs ~md_path label);
          i := next
      | None ->
          Buffer.add_char buf '[';
          incr i
    end else if c = '&' then begin
      match parse_entity s !i n with
      | Some (text, next) ->
          Buffer.add_string buf text;
          i := next
      | None ->
          Buffer.add_char buf '&';
          incr i
    end else if c = '<' then begin
      match String.index_from_opt s (!i + 1) '>' with
      | Some gt ->
          let inner = sub s (!i + 1) (gt - !i - 1) in
          let lower = String.lowercase_ascii inner in
          if starts_with lower "http://" || starts_with lower "https://"
             || starts_with lower "mailto:" || String.contains inner '@' then
            Buffer.add_string buf inner
          else if starts_with lower "br" then Buffer.add_char buf ' '
          else ();
          i := gt + 1
      | None ->
          Buffer.add_char buf '<';
          incr i
    end else if c = '*' || c = '_' || c = '~' then
      incr i
    else begin
      Buffer.add_char buf c;
      incr i
    end
  done;
  Buffer.contents buf

(* ── 块级解析辅助 ── *)

let is_blank line = trim_ws line = ""

let fence_info line =
  let t = ltrim_spaces line in
  let indent = leading_spaces line in
  if indent > 3 then None
  else if starts_with t "```" then
    let rec count i =
      if i < String.length t && t.[i] = '`' then count (i + 1) else i
    in
    let len = count 0 in
    if len >= 3 then Some ('`', len, sub t len (String.length t - len))
    else None
  else if starts_with t "~~~" then
    let rec count i =
      if i < String.length t && t.[i] = '~' then count (i + 1) else i
    in
    let len = count 0 in
    if len >= 3 then Some ('~', len, sub t len (String.length t - len))
    else None
  else None

let is_fence_close char count line =
  let t = trim_ws line in
  if t = "" || t.[0] <> char then false
  else begin
    let n = String.length t in
    let i = ref 0 in
    while !i < n && t.[!i] = char do incr i done;
    !i >= count && trim_ws (sub t !i (n - !i)) = ""
  end

let parse_atx_heading line =
  let indent = leading_spaces line in
  if indent > 3 then None
  else
    let t = ltrim_spaces line in
    let n = String.length t in
    let i = ref 0 in
    while !i < n && t.[!i] = '#' do incr i done;
    let level = !i in
    if level < 1 || level > 6 then None
    else if !i < n && not (is_space t.[!i]) then None
    else
      let rest = trim_ws (sub t !i (n - !i)) in
      (* 去掉结尾的可选 # 序列 *)
      let rest =
        let m = String.length rest in
        let j = ref (m - 1) in
        while !j >= 0 && rest.[!j] = '#' do decr j done;
        if !j < m - 1 && (!j < 0 || is_space rest.[!j]) then
          trim_ws (sub rest 0 (!j + 1))
        else rest
      in
      Some (level, rest)

let setext_level line =
  let t = trim_ws line in
  if t = "" then None
  else
    let c = t.[0] in
    if c <> '=' && c <> '-' then None
    else begin
      let ok = ref true in
      String.iter (fun ch -> if ch <> c && ch <> ' ' && ch <> '\t' then ok := false) t;
      if !ok then Some (if c = '=' then 1 else 2) else None
    end

let is_hr line =
  let t = trim_ws line in
  if String.length t < 3 then false
  else begin
    let c = ref '\000' and count = ref 0 and ok = ref true in
    String.iter (fun ch ->
      if ch = ' ' || ch = '\t' then ()
      else if ch = '*' || ch = '-' || ch = '_' then begin
        if !c = '\000' then c := ch;
        if ch = !c then incr count else ok := false
      end else ok := false
    ) t;
    !ok && !count >= 3
  end

let parse_list_marker line =
  let n = String.length line in
  let i = ref 0 in
  while !i < n && !i < 4 && (line.[!i] = ' ' || line.[!i] = '\t') do incr i done;
  let indent = !i in
  if !i >= n then None
  else if (line.[!i] = '-' || line.[!i] = '*' || line.[!i] = '+')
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

let is_blockquote_line line =
  let indent = leading_spaces line in
  if indent > 3 then false
  else
    let t = ltrim_spaces line in
    String.length t > 0 && t.[0] = '>'

let strip_blockquote line =
  let t = ltrim_spaces line in
  if String.length t > 0 && t.[0] = '>' then begin
    let rest = sub t 1 (String.length t - 1) in
    if String.length rest > 0 && rest.[0] = ' ' then
      sub rest 1 (String.length rest - 1)
    else rest
  end else line

let split_table_row line =
  let t = trim_ws line in
  let n = String.length t in
  let t =
    if n > 0 && t.[0] = '|' then sub t 1 (n - 1) else t
  in
  let t =
    let m = String.length t in
    if m > 0 && t.[m - 1] = '|' then sub t 0 (m - 1) else t
  in
  let cells = ref [] and buf = Buffer.create 32 in
  let m = String.length t in
  let i = ref 0 in
  while !i < m do
    let c = t.[!i] in
    if c = '\\' && !i + 1 < m && t.[!i + 1] = '|' then begin
      Buffer.add_char buf '|';
      i := !i + 2
    end else if c = '|' then begin
      cells := trim_ws (Buffer.contents buf) :: !cells;
      Buffer.clear buf;
      incr i
    end else begin
      Buffer.add_char buf c;
      incr i
    end
  done;
  cells := trim_ws (Buffer.contents buf) :: !cells;
  List.rev !cells

let is_table_separator line =
  if not (String.contains line '|') then false
  else
    let cells = split_table_row line in
    cells <> [] &&
    List.for_all (fun cell ->
      let cell = trim_ws cell in
      cell <> "" &&
      let has_dash = ref false in
      let ok = ref true in
      String.iter (fun c ->
        if c = '-' then has_dash := true
        else if c <> ':' && c <> ' ' && c <> '\t' then ok := false
      ) cell;
      !ok && !has_dash
    ) cells

let parse_ref_def line =
  let t = ltrim_spaces line in
  let n = String.length t in
  if n < 4 || t.[0] <> '[' then None
  else
    match String.index_opt t ']' with
    | None -> None
    | Some rb ->
        if rb + 1 < n && t.[rb + 1] = ':' then begin
          let id = trim_ws (sub t 1 (rb - 1)) in
          let rest = trim_ws (sub t (rb + 2) (n - rb - 2)) in
          let url = parse_link_dest rest in
          if id <> "" && url <> "" then Some (id, url) else None
        end else None

let build_blocks ~(refs : refs) ~(md_path : string) (lines : string array)
    (start : int) : (int * string) list =
  let n = Array.length lines in
  let blocks = ref [] in
  let add_text_block (hlevel : int) (raw : string) =
    let rendered = render_inline ~refs ~md_path raw in
    let text = normalize_text rendered in
    if text <> "" then begin
      match only_inline_images text with
      | Some paths when paths <> [] ->
          List.iter (fun p ->
            blocks := (0, block_image_prefix ^ p ^ "\002") :: !blocks
          ) paths
      | _ -> blocks := (hlevel, text) :: !blocks
    end
  in
  let add_plain_block (hlevel : int) (text : string) =
    let text = normalize_text text in
    if text <> "" then blocks := (hlevel, text) :: !blocks
  in
  let is_table_start idx =
    idx + 1 < n
    && String.contains lines.(idx) '|'
    && is_table_separator lines.(idx + 1)
  in
  let is_block_start idx =
    let line = lines.(idx) in
    is_blank line
    || fence_info line <> None
    || parse_atx_heading line <> None
    || is_hr line
    || setext_level line <> None
    || parse_list_marker line <> None
    || is_blockquote_line line
    || is_table_start idx
    || parse_ref_def line <> None
  in
  let i = ref start in
  while !i < n do
    let line = lines.(!i) in
    if is_blank line then incr i
    else
      match fence_info line with
      | Some (fchar, flen, _info) ->
          incr i;
          while !i < n && not (is_fence_close fchar flen lines.(!i)) do
            add_plain_block 0 lines.(!i);
            incr i
          done;
          if !i < n then incr i
      | None ->
          (match parse_atx_heading line with
           | Some (level, rest) ->
               add_text_block level rest;
               incr i
           | None ->
               if parse_ref_def line <> None then incr i
               else if is_hr line then incr i
               else if setext_level line <> None then incr i
               else if is_blockquote_line line then begin
                 let parts = ref [] in
                 let stop = ref false in
                 while !i < n && not !stop && is_blockquote_line lines.(!i) do
                   let q = strip_blockquote lines.(!i) in
                   if is_blank q then begin
                     (match !parts with
                      | [] -> ()
                      | _ ->
                          add_text_block 0 (List.fold_left smart_join "" (List.rev !parts));
                          parts := []);
                     incr i
                   end else begin
                     parts := q :: !parts;
                     incr i
                   end
                 done;
                 (match !parts with
                  | [] -> ()
                  | _ ->
                      add_text_block 0 (List.fold_left smart_join "" (List.rev !parts)));
                 stop := true
               end else
                 match parse_list_marker line with
                 | Some (indent, prefix, rest) ->
                     let item = ref rest in
                     incr i;
                     let continue = ref true in
                     while !i < n && !continue do
                       let next_line = lines.(!i) in
                       if is_blank next_line then continue := false
                       else if leading_spaces next_line > indent
                               && parse_list_marker next_line = None
                               && not (is_blank next_line)
                       then begin
                         item := smart_join !item (trim_ws next_line);
                         incr i
                       end else continue := false
                     done;
                     add_text_block 0 (prefix ^ !item)
                 | None ->
                     if is_table_start !i then begin
                       let header = split_table_row lines.(!i) in
                       let render_row cells =
                         let rendered =
                           List.map (fun c ->
                             normalize_text (render_inline ~refs ~md_path c)
                           ) cells
                         in
                         String.concat "  " (List.filter (fun c -> c <> "") rendered)
                       in
                       add_plain_block 0 (render_row header);
                       i := !i + 2;  (* 跳过表头与分隔行 *)
                       while !i < n && not (is_blank lines.(!i))
                             && String.contains lines.(!i) '|' do
                         let cells = split_table_row lines.(!i) in
                         add_plain_block 0 (render_row cells);
                         incr i
                       done
                     end else begin
                       match setext_level (if !i + 1 < n then lines.(!i + 1) else "") with
                       | Some level ->
                           add_text_block level (trim_ws line);
                           i := !i + 2
                       | None ->
                           (* 普通段落：收集连续非空且非块起始的行 *)
                           let parts = ref [trim_ws line] in
                           incr i;
                           while !i < n && not (is_block_start !i) do
                             parts := trim_ws lines.(!i) :: !parts;
                             incr i
                           done;
                           (match !parts with
                            | [] -> ()
                            | _ ->
                                add_text_block 0
                                  (List.fold_left smart_join "" (List.rev !parts)))
                     end)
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
    (* YAML front matter *)
    let fm_title = ref "" in
    let fm_author = ref "" in
    let start = ref 0 in
    if n >= 2 && trim_ws lines.(0) = "---" then begin
      let rec find_close j =
        if j >= n then None
        else
          let t = trim_ws lines.(j) in
          if t = "---" || t = "..." then Some j else find_close (j + 1)
      in
      match find_close 1 with
      | Some close_idx ->
          for j = 1 to close_idx - 1 do
            let line = lines.(j) in
            match String.index_opt line ':' with
            | None -> ()
            | Some c ->
                let key = String.lowercase_ascii (trim_ws (sub line 0 c)) in
                let value = trim_ws (sub line (c + 1) (String.length line - c - 1)) in
                let value =
                  let m = String.length value in
                  if m >= 2 && ((value.[0] = '"' && value.[m - 1] = '"')
                                || (value.[0] = '\'' && value.[m - 1] = '\''))
                  then String.sub value 1 (m - 2)
                  else value
                in
                if key = "title" then fm_title := value
                else if key = "author" then fm_author := value
          done;
          start := close_idx + 1
      | None -> ()
    end;
    (* 引用式定义：先扫描（跳过围栏代码块） *)
    let refs : refs = Hashtbl.create 16 in
    let is_ref_line = Array.make n false in
    let in_fence = ref None in
    for idx = !start to n - 1 do
      let line = lines.(idx) in
      (match !in_fence with
       | Some (fchar, flen) ->
           if is_fence_close fchar flen line then in_fence := None
       | None ->
           (match fence_info line with
            | Some (fchar, flen, _) -> in_fence := Some (fchar, flen)
            | None ->
                (match parse_ref_def line with
                 | Some (id, url) ->
                     Hashtbl.replace refs (normalize_ref_id id) url;
                     is_ref_line.(idx) <- true
                 | None -> ())))
    done;
    (* 把引用定义行替换为空行，避免正文误解析 *)
    let cleaned = Array.copy lines in
    for idx = !start to n - 1 do
      if is_ref_line.(idx) then cleaned.(idx) <- ""
    done;
    let blocks =
      build_blocks ~refs ~md_path:path cleaned !start
    in
    let base = Filename.basename path in
    let file_title =
      try Filename.chop_extension base with Invalid_argument _ -> base
    in
    let doc_title =
      let t = collapse_spaces !fm_title in
      if t <> "" then t
      else if file_title <> "" then file_title
      else "Unknown"
    in
    let doc_author =
      let a = collapse_spaces !fm_author in
      if a <> "" then a else "Unknown"
    in
    let has_heading = List.exists (fun (h, _) -> h > 0) blocks in
    let chapters =
      if blocks = [] then []
      else if not has_heading then
        [{
          c_title = doc_title;
          c_paragraphs =
            List.map (fun (_, t) -> { p_text = t; p_tag = "p" }) blocks;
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
        ) blocks;
        flush_chapter ();
        List.rev !chapters
      end
    in
    if chapters = [] then Error "Markdown document contains no readable text"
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
