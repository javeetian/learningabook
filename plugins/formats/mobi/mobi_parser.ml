(** MOBI / AZW / KF8 静态格式解析器。

    支持：
    - Palm Database (PDB) 容器、BOOKMOBI 文件
    - PalmDOC 无压缩（1）与 PalmDOC LZ77（2）压缩
    - 文本编码 UTF-8（65001）与 Windows-1252（1252）
    - EXTH 元数据：书名、作者、封面偏移
    - 正文插图与封面图片提取到临时文件
    - MOBI 6：HTML 目录/导航链接提取、正文分章、图片 recindex
    - KF8 / AZW3：FDST 流表、SKEL/DIV 索引重建 XHTML、NCX 索引生成目录

    加密文件（DRM）和 HUFF/CDIC 压缩暂不支持，返回明确错误。 *)

open Book_format

(* ── 基本字节读取与字符串工具 ── *)

let u8 (s : string) (off : int) : int =
  if off >= 0 && off < String.length s then Char.code s.[off] else 0

let u16 (s : string) (off : int) : int =
  (u8 s off lsl 8) lor u8 s (off + 1)

let u32 (s : string) (off : int) : int =
  (u8 s off lsl 24) lor (u8 s (off + 1) lsl 16)
  lor (u8 s (off + 2) lsl 8) lor u8 s (off + 3)

let sub (s : string) (off : int) (len : int) : string =
  let n = String.length s in
  if len <= 0 || off < 0 || off >= n then ""
  else
    let len = min len (n - off) in
    String.sub s off len

let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012'

let trim_nul (s : string) : string =
  let n = String.length s in
  let is_t c = is_space c || c = '\000' in
  let a = ref 0 in
  while !a < n && is_t s.[!a] do incr a done;
  let b = ref (n - 1) in
  while !b >= !a && is_t s.[!b] do decr b done;
  if !b < !a then "" else String.sub s !a (!b - !a + 1)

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
  else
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

let find_last_sub_ci (hay : string) (needle : string) : int option =
  let n = String.length hay and m = String.length needle in
  if m = 0 || m > n then None
  else begin
    let eq_at i =
      let rec loop j =
        if j >= m then true
        else if Char.lowercase_ascii hay.[i + j] = Char.lowercase_ascii needle.[j]
        then loop (j + 1) else false
      in
      loop 0
    in
    let rec loop i =
      if i < 0 then None
      else if eq_at i then Some i
      else loop (i - 1)
    in
    loop (n - m)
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

let collapse_spaces (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let last_space = ref true in
  String.iter (fun c ->
    if c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012' then begin
      if not !last_space && Buffer.length buf > 0 then Buffer.add_char buf ' ';
      last_space := true
    end else begin
      Buffer.add_char buf c;
      last_space := false
    end
  ) s;
  trim_nul (Buffer.contents buf)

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

let cp1252_80 = [|
  0x20AC; 0x0081; 0x201A; 0x0192; 0x201E; 0x2026; 0x2020; 0x2021;
  0x02C6; 0x2030; 0x0160; 0x2039; 0x0152; 0x008D; 0x017D; 0x008F;
  0x0090; 0x2018; 0x2019; 0x201C; 0x201D; 0x2022; 0x2013; 0x2014;
  0x02DC; 0x2122; 0x0161; 0x203A; 0x0153; 0x009D; 0x017E; 0x0178;
|]

let decode_bytes (encoding : int) (s : string) : string =
  if encoding = 65001 then s
  else begin
    let buf = Buffer.create (String.length s * 2) in
    String.iter (fun c ->
      let b = Char.code c in
      let cp =
        if b >= 0x80 && b <= 0x9F then cp1252_80.(b - 0x80)
        else b
      in
      utf8_add buf cp
    ) s;
    Buffer.contents buf
  end

(* ── Palm Database 容器 ── *)

type pdb = {
  data : string;
  offsets : int array;  (* 长度 = 记录数 + 1，最后一项为文件长度 *)
}

let num_records (p : pdb) : int = Array.length p.offsets - 1

let pdb_record (p : pdb) (i : int) : string =
  if i < 0 || i >= num_records p then ""
  else
    let s = p.offsets.(i) and e = p.offsets.(i + 1) in
    if s < 0 || e < s || e > String.length p.data then ""
    else String.sub p.data s (e - s)

let parse_pdb (data : string) : (pdb, string) result =
  let n = String.length data in
  if n < 78 then Error "File too small to be a PalmDB/MOBI file"
  else if sub data 60 4 <> "BOOK" || sub data 64 4 <> "MOBI" then
    Error "Not a MOBI/AZW file (missing BOOKMOBI PalmDB header)"
  else
    let count = u16 data 76 in
    if count <= 0 || 78 + 8 * count > n then
      Error "Invalid PalmDB record list"
    else begin
      let offsets = Array.make (count + 1) 0 in
      let ok = ref true in
      for i = 0 to count - 1 do
        let off = u32 data (78 + 8 * i) in
        if off < 78 || off >= n then ok := false;
        offsets.(i) <- off
      done;
      offsets.(count) <- n;
      for i = 0 to count - 1 do
        if offsets.(i) > offsets.(i + 1) then ok := false
      done;
      if not !ok then Error "Invalid PalmDB record offsets"
      else Ok { data; offsets }
    end

(* ── MOBI 文本记录去尾与解压 ── *)

(** 读取记录末尾错误编码的“反向 varint”，返回该尾部条目大小 *)
let sizeof_trailing_entry (rec_bytes : string) (psize : int) : int =
  let result = ref 0 and bitpos = ref 0 and p = ref psize in
  let stop = ref false in
  while (not !stop) && !p > 0 && !bitpos < 28 do
    decr p;
    let v = Char.code rec_bytes.[!p] in
    result := !result lor ((v land 0x7f) lsl !bitpos);
    bitpos := !bitpos + 7;
    if (v land 0x80) <> 0 then stop := true
  done;
  !result

let trailing_bytes_size (rec_bytes : string) (flags : int) : int =
  if flags = 0 then 0
  else begin
    let size = String.length rec_bytes in
    let num = ref 0 in
    let aborted = ref false in
    let f = ref (flags lsr 1) in
    while !f <> 0 && not !aborted do
      if !f land 1 <> 0 then begin
        let psize = size - !num in
        if psize <= 0 then aborted := true
        else begin
          let sz = sizeof_trailing_entry rec_bytes psize in
          if sz < 0 || sz > psize then aborted := true
          else num := !num + sz
        end
      end;
      f := !f lsr 1
    done;
    if (not !aborted) && flags land 1 <> 0 then begin
      let off = size - !num - 1 in
      if off >= 0 && off < size then begin
        let add = (Char.code rec_bytes.[off] land 3) + 1 in
        if !num + add <= size then num := !num + add
      end
    end;
    if !num > size then 0 else !num
  end

let palmdoc_decompress (s : string) : string =
  let out = Buffer.create (String.length s * 2) in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let c = Char.code s.[!i] in
    incr i;
    if c = 0 then Buffer.add_char out '\000'
    else if c <= 8 then begin
      let len = min c (n - !i) in
      Buffer.add_substring out s !i len;
      i := !i + len
    end else if c <= 0x7f then Buffer.add_char out (Char.chr c)
    else if c <= 0xbf then begin
      if !i < n then begin
        let c2 = Char.code s.[!i] in
        incr i;
        let v = (c lsl 8) lor c2 in
        let dist = (v lsr 3) land 0x7ff in
        let len = (v land 7) + 3 in
        if dist > 0 && dist <= Buffer.length out then
          for _ = 1 to len do
            let b = Buffer.nth out (Buffer.length out - dist) in
            Buffer.add_char out b
          done
      end
    end else begin
      Buffer.add_char out ' ';
      Buffer.add_char out (Char.chr (c lxor 0x80))
    end
  done;
  Buffer.contents out

let extract_raw_text (pdb : pdb) ~(compression : int) ~(text_records : int)
    ~(extra_flags : int) : (string, string) result =
  if compression <> 1 && compression <> 2 then
    Error
      (if compression = 17480 then
         "HUFF/CDIC compressed MOBI files are not supported yet"
       else Printf.sprintf "Unsupported PalmDOC compression type %d" compression)
  else if text_records <= 0 || text_records >= num_records pdb then
    Error "Invalid MOBI text record count"
  else begin
    let buf = Buffer.create 65536 in
    let ok = ref true in
    for r = 1 to text_records do
      let rec_bytes = pdb_record pdb r in
      let skip = trailing_bytes_size rec_bytes extra_flags in
      let raw_len = max 0 (String.length rec_bytes - skip) in
      let raw = sub rec_bytes 0 raw_len in
      let data = if compression = 1 then raw else palmdoc_decompress raw in
      Buffer.add_string buf data
    done;
    if not !ok then Error "Failed to read MOBI text records"
    else Ok (Buffer.contents buf)
  end

(** 读取记录中的 EXTH 字段（按出现顺序） *)
let parse_exth (r0 : string) (mobi_len : int) : (int * string) list =
  let start = 16 + mobi_len in
  if sub r0 start 4 <> "EXTH" then []
  else begin
    let len = u32 r0 (start + 4) in
    let count = u32 r0 (start + 8) in
    let end_pos = min (String.length r0) (start + max 12 len) in
    let pos = ref (start + 12) in
    let acc = ref [] in
    let i = ref 0 in
    while !i < count && !pos + 8 <= end_pos do
      let typ = u32 r0 !pos in
      let l = u32 r0 (!pos + 4) in
      if l < 8 || !pos + l > end_pos then i := count
      else begin
        let data = sub r0 (!pos + 8) (l - 8) in
        acc := (typ, data) :: !acc;
        pos := !pos + l;
        incr i
      end
    done;
    List.rev !acc
  end

let exth_text (fields : (int * string) list) (typ : int) (encoding : int)
    : string =
  let rec find = function
    | [] -> ""
    | (t, data) :: rest ->
        if t = typ then trim_nul (decode_bytes encoding data) else find rest
  in
  find fields

let exth_uint (fields : (int * string) list) (typ : int) : int option =
  let rec find = function
    | [] -> None
    | (t, data) :: rest ->
        if t = typ && String.length data >= 4 then Some (u32 data 0)
        else find rest
  in
  find fields

type mobi_info = {
  encoding : int;
  version : int;
  extra_flags : int;
  first_image_index : int;  (* -1 表示无效 *)
  title : string;
  author : string;
  cover_offset : int option;
  ncx_idx : int option;
  div_idx : int option;
  skel_idx : int option;
}

let valid_index (pdb : pdb) (v : int) : int option =
  if v > 0 && v < num_records pdb then Some v else None

let parse_mobi_info (pdb : pdb) (r0 : string) : (mobi_info, string) result =
  let n = String.length r0 in
  if n < 16 + 24 || sub r0 16 4 <> "MOBI" then
    Error "Invalid MOBI header"
  else
    let m off = u32 r0 (16 + off) in
    let header_len = m 4 in
    let encoding = m 12 in
    let version = m 20 in
    let first_image_raw = m 92 in
    let first_image_index =
      if first_image_raw > 0 && first_image_raw < num_records pdb then first_image_raw
      else -1
    in
    let extra_flags = if header_len >= 228 then m 224 else 0 in
    let full_off = m 68 in
    let full_len = m 72 in
    let full_name =
      if full_off >= 0 && full_len > 0 && full_off + full_len <= n then
        trim_nul (decode_bytes encoding (sub r0 full_off full_len))
      else ""
    in
    let exth_fields = parse_exth r0 header_len in
    let title =
      let t = exth_text exth_fields 503 encoding in
      if t <> "" then t
      else if full_name <> "" then full_name
      else "Unknown"
    in
    let author =
      let a = exth_text exth_fields 100 encoding in
      if a <> "" then a
      else
        let c = exth_text exth_fields 108 encoding in
        if c <> "" then c else "Unknown"
    in
    let cover_offset = exth_uint exth_fields 201 in
    let ncx_idx =
      if version >= 8 && header_len >= 0xf0 then valid_index pdb (m 0xe4) else None
    in
    let div_idx =
      if version >= 8 && header_len >= 0xf0 then valid_index pdb (m 0xe8) else None
    in
    let skel_idx =
      if version >= 8 && header_len >= 0xf0 then valid_index pdb (m 0xec) else None
    in
    Ok {
      encoding; version; extra_flags; first_image_index;
      title; author; cover_offset; ncx_idx; div_idx; skel_idx;
    }

(* ── 图片提取 ── *)

let image_ext_of_bytes (s : string) : string option =
  let n = String.length s in
  if n >= 3 && u8 s 0 = 0xff && u8 s 1 = 0xd8 && u8 s 2 = 0xff then Some ".jpg"
  else if n >= 8 && sub s 0 8 = "\137PNG\r\n\026\n" then Some ".png"
  else if n >= 6 && (sub s 0 6 = "GIF87a" || sub s 0 6 = "GIF89a") then Some ".gif"
  else if n >= 2 && sub s 0 2 = "BM" then Some ".bmp"
  else if n >= 12 && sub s 0 4 = "RIFF" && sub s 8 4 = "WEBP" then Some ".webp"
  else None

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

let cover_image_of (pdb : pdb) (info : mobi_info)
    : (string * string) option =
  let try_record idx =
    if idx < 0 || idx >= num_records pdb then None
    else
      let bytes = pdb_record pdb idx in
      match image_ext_of_bytes bytes with
      | Some ext when String.length bytes > 0 -> Some (ext, bytes)
      | _ -> None
  in
  match info.cover_offset, info.first_image_index with
  | Some off, fi when fi >= 0 -> try_record (fi + off)
  | None, fi when fi >= 0 -> try_record fi
  | _ -> None

let make_image_resolver (pdb : pdb) (info : mobi_info)
    : (string * string) list -> string option =
  let cache : (int, string option) Hashtbl.t = Hashtbl.create 32 in
  let by_recindex_rec idx =
    match Hashtbl.find_opt cache idx with
    | Some r -> r
    | None ->
        let result =
          if info.first_image_index < 0 || idx <= 0 then None
          else
            let rec_idx = info.first_image_index + idx - 1 in
            if rec_idx < 0 || rec_idx >= num_records pdb then None
            else
              let bytes = pdb_record pdb rec_idx in
              match image_ext_of_bytes bytes with
              | Some ext -> temp_image_file bytes ext
              | None -> None
        in
        Hashtbl.replace cache idx result;
        result
  in
  fun attrs ->
    let attr name = List.assoc_opt name attrs in
    match Option.bind (attr "recindex") parse_dec_int with
    | Some idx -> by_recindex_rec idx
    | None ->
        (match attr "src" with
         | Some src ->
             let lower = String.lowercase_ascii src in
             let prefix = "kindle:embed:" in
             let plen = String.length prefix in
             if String.length lower >= plen && String.sub lower 0 plen = prefix then begin
               let rest = String.sub src plen (String.length src - plen) in
               let hex =
                 let rec stop i =
                   if i >= String.length rest then i
                   else match rest.[i] with
                     | '?' | '#' | '&' -> i
                     | _ -> stop (i + 1)
                 in
                 stop 0
               in
               let digits = String.sub rest 0 hex in
               match parse_hex_int digits with
               | Some idx -> by_recindex_rec idx
               | None -> None
             end else None
         | None -> None)

(* ── HTML 实体与标签解析 ── *)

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
          let lower = String.lowercase_ascii token in
          match lower with
          | "amp" -> Some ("&", next)
          | "lt" -> Some ("<", next)
          | "gt" -> Some (">", next)
          | "quot" -> Some ("\"", next)
          | "apos" -> Some ("'", next)
          | "nbsp" -> Some (" ", next)
          | _ -> None
        end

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
            attrs := (aname, value) :: !attrs
          end
        end
      done;
      Some { h_close = is_close; h_name = name; h_attrs = List.rev !attrs;
             h_self_closing = !self_closing; h_next = !j }
    end
  end

let is_block_tag = function
  | "p" | "div" | "blockquote" | "li" | "ul" | "ol" | "tr" | "td" | "th"
  | "table" | "h1" | "h2" | "h3" | "h4" | "h5" | "h6" | "section"
  | "article" | "header" | "footer" | "pre" | "hr" | "br" | "dt" | "dd"
  | "center" | "figure" | "figcaption" | "aside" | "nav" | "main"
  | "mbp:pagebreak" -> true
  | _ -> false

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
      if c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012' then
        loop (pos + 1) acc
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

let extract_paragraphs ~(resolve_image : (string * string) list -> string option)
    (html : string) : paragraph list =
  let paragraphs = ref [] in
  let buf = Buffer.create 256 in
  let last_space = ref true in
  let add_space () =
    if Buffer.length buf > 0 && not !last_space then begin
      Buffer.add_char buf ' ';
      last_space := true
    end
  in
  let add_string_no_space s =
    if s <> "" then begin
      Buffer.add_string buf s;
      last_space := false
    end
  in
  let flush () =
    let s = trim_nul (Buffer.contents buf) in
    Buffer.clear buf;
    last_space := true;
    if s <> "" then begin
      match only_inline_images s with
      | Some paths when paths <> [] ->
          List.iter (fun path ->
            paragraphs :=
              { p_text = block_image_prefix ^ path ^ "\002"; p_tag = "p" }
              :: !paragraphs
          ) paths
      | _ ->
          paragraphs := { p_text = s; p_tag = "p" } :: !paragraphs
    end
  in
  let add_text_range start_pos stop_pos =
    let i = ref start_pos in
    while !i < stop_pos do
      let c = html.[!i] in
      if c = '&' then begin
        match parse_entity html !i stop_pos with
        | Some (text, next) ->
            if text = " " then add_space ()
            else add_string_no_space text;
            i := next
        | None ->
            add_string_no_space "&";
            incr i
      end else if is_space c then begin
        add_space ();
        incr i
      end else begin
        Buffer.add_char buf c;
        last_space := false;
        incr i
      end
    done
  in
  let n = String.length html in
  let i = ref 0 in
  let skip_tag : string option ref = ref None in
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
                      && (tag.h_name = "script" || tag.h_name = "style"
                          || tag.h_name = "head")
                      && not tag.h_self_closing
                   then skip_tag := Some tag.h_name
                   else if tag.h_name = "img" || tag.h_name = "image" then begin
                     if not tag.h_close then begin
                       (match resolve_image tag.h_attrs with
                        | Some path ->
                            Buffer.add_string buf
                              (inline_image_prefix ^ path ^ "\002");
                            last_space := false
                        | None -> ())
                     end
                   end else if is_block_tag tag.h_name then flush ())
        end
  done;
  flush ();
  List.rev !paragraphs

(* ── 封面/目录辅助 ── *)

let extract_guide (raw : string) : int option * int option =
  let toc_pos = ref None and text_pos = ref None in
  (match find_sub_ci raw "<guide" with
   | None -> ()
   | Some gs ->
       let region_end =
         match find_sub_ci raw "</guide>" with
         | Some e -> e + 8
         | None -> String.length raw
       in
       let i = ref gs in
       while !i < region_end do
         match find_sub_from raw ~start:!i ~ci:true "<reference" with
         | Some p when p < region_end ->
             (match parse_tag_at raw p with
              | Some tag ->
                  if (not tag.h_close) && tag.h_name = "reference" then begin
                    let typ =
                      match List.assoc_opt "type" tag.h_attrs with
                      | Some t -> String.lowercase_ascii (String.trim t)
                      | None -> ""
                    in
                    let filepos =
                      match List.assoc_opt "filepos" tag.h_attrs with
                      | Some f -> parse_dec_int f
                      | None -> None
                    in
                    (match typ, filepos with
                     | "toc", Some p -> toc_pos := Some p
                     | "text", Some p -> text_pos := Some p
                     | _ -> ())
                  end;
                  i := tag.h_next
              | None -> i := p + 1)
         | _ -> i := region_end
       done);
  (!toc_pos, !text_pos)

let parse_toc_links (region : string) : (int * string * int) list =
  let links = ref [] in
  let block_depth = ref 0 in
  let list_depth = ref 0 in
  let open_link : (int * int * Buffer.t * bool ref) option ref = ref None in
  let n = String.length region in
  let i = ref 0 in
  let add_text start_pos stop_pos =
    match !open_link with
    | None -> ()
    | Some (_, _, buf, last_space) ->
        let j = ref start_pos in
        while !j < stop_pos do
          let c = region.[!j] in
          if c = '&' then begin
            match parse_entity region !j stop_pos with
            | Some (text, next) ->
                if text = " " then begin
                  if Buffer.length buf > 0 && not !last_space then begin
                    Buffer.add_char buf ' ';
                    last_space := true
                  end
                end else begin
                  Buffer.add_string buf text;
                  last_space := false
                end;
                j := next
            | None ->
                Buffer.add_char buf '&';
                last_space := false;
                incr j
          end else if is_space c then begin
            if Buffer.length buf > 0 && not !last_space then begin
              Buffer.add_char buf ' ';
              last_space := true
            end;
            incr j
          end else begin
            Buffer.add_char buf c;
            last_space := false;
            incr j
          end
        done
  in
  while !i < n do
    match String.index_from_opt region !i '<' with
    | None ->
        add_text !i n;
        i := n
    | Some lt ->
        if lt > !i then add_text !i lt;
        if lt + 4 <= n && String.sub region lt 4 = "<!--" then begin
          (match find_sub_from region ~start:(lt + 4) "-->" with
           | Some e -> i := e + 3
           | None -> i := n)
        end else begin
          match parse_tag_at region lt with
          | None -> i := lt + 1
          | Some tag ->
              i := tag.h_next;
              if tag.h_close then begin
                (match tag.h_name with
                 | "blockquote" ->
                     if !block_depth > 0 then decr block_depth
                 | "ul" | "ol" ->
                     if !list_depth > 0 then decr list_depth
                 | _ -> ());
                if tag.h_name = "a" then begin
                  match !open_link with
                  | Some (target, dep, buf, _) ->
                      let title = collapse_spaces (Buffer.contents buf) in
                      if title <> "" then (target, title, dep) |> fun x -> links := x :: !links;
                      open_link := None
                  | None -> ()
                end
              end else begin
                (match tag.h_name with
                 | "blockquote" -> incr block_depth
                 | "ul" | "ol" -> incr list_depth
                 | _ -> ());
                if tag.h_name = "a" then begin
                  match List.assoc_opt "filepos" tag.h_attrs with
                  | Some fp ->
                      (match parse_dec_int fp with
                       | Some target ->
                           open_link :=
                             Some (target, !block_depth + max 0 (!list_depth - 1), Buffer.create 32, ref true)
                       | None -> ())
                  | None -> ()
                end
              end
        end
  done;
  List.rev !links

let subtract_range (s : int) (e : int) (rs : int) (re : int)
    : (int * int) list =
  if e <= s then []
  else if re <= s || rs >= e then [(s, e)]
  else begin
    let acc = ref [] in
    if s < rs then acc := (s, min rs e) :: !acc;
    if e > re then acc := (max s re, e) :: !acc;
    List.rev !acc
  end

let raw_ranges_to_utf8 (raw : string) (encoding : int)
    (ranges : (int * int) list) : string =
  let buf = Buffer.create 1024 in
  let raw_len = String.length raw in
  List.iter (fun (s, e) ->
    let s = max 0 (min raw_len s) and e = max 0 (min raw_len e) in
    if e > s then Buffer.add_substring buf raw s (e - s)
  ) ranges;
  decode_bytes encoding (Buffer.contents buf)

let chapter_text_from_ranges ~resolve_image ~encoding (raw : string)
    (ranges : (int * int) list) : paragraph list =
  let html = raw_ranges_to_utf8 raw encoding ranges in
  extract_paragraphs ~resolve_image html

let sum_chars (chapters : chapter list) : int =
  List.fold_left (fun acc ch ->
    List.fold_left (fun a p -> a + String.length p.p_text) acc ch.c_paragraphs
  ) 0 chapters

(* ── MOBI 6 文本解析 ── *)

let parse_mobi6_html ~(info : mobi_info) ~(raw : string)
    ~(resolve_image : (string * string) list -> string option)
    ~(doc_title : string) : chapter list =
  let raw_len = String.length raw in
  let body_start =
    match find_sub_ci raw "<body" with
    | Some p ->
        (match String.index_from_opt raw p '>' with
         | Some gt -> gt + 1
         | None -> p)
    | None -> 0
  in
  let body_end =
    match find_sub_ci raw "</body" with
    | Some p -> p
    | None -> raw_len
  in
  let body_start = max 0 (min raw_len body_start) in
  let body_end = max body_start (min raw_len body_end) in
  let toc_filepos, _ = extract_guide raw in
  let toc_range, toc_entries =
    match toc_filepos with
    | Some ts when ts >= 0 && ts < raw_len ->
        let mid = (body_start + body_end) / 2 in
        let toc_at_end = ts > mid in
        let region_end =
          if toc_at_end then body_end
          else begin
            let candidates =
              if body_end > ts then
                parse_toc_links
                  (decode_bytes info.encoding (sub raw ts (body_end - ts)))
              else []
            in
            let first_target =
              List.fold_left (fun acc (t, title, _) ->
                if title <> "" && t > ts && t <= body_end && t < acc then t
                else acc
              ) body_end candidates
            in
            if first_target < body_end then first_target
            else
              match find_sub_from raw ~start:ts ~ci:true "<mbp:pagebreak" with
              | Some bp when bp > ts && bp < body_end -> bp
              | _ -> body_end
          end
        in
        if region_end > ts then begin
          let region =
            decode_bytes info.encoding (sub raw ts (region_end - ts))
          in
          (Some (ts, region_end), parse_toc_links region)
        end else (Some (ts, ts), [])
    | _ -> (None, [])
  in
  let unique_entries =
    let entries =
      List.filter (fun (target, title, _) ->
        title <> "" && target >= 0 && target < raw_len
      ) toc_entries
    in
    let sorted =
      List.stable_sort (fun (t1, _, _) (t2, _, _) -> compare t1 t2) entries
    in
    let rec dedup = function
      | [] -> []
      | [x] -> [x]
      | (t1, _, _ as a) :: ((t2, _, _ as b) :: rest) ->
          if t1 = t2 then dedup (a :: rest) else a :: dedup (b :: rest)
    in
    dedup sorted
  in
  let exclude_toc ranges =
    match toc_range with
    | None -> ranges
    | Some (ts, te) ->
        List.concat_map (fun (s, e) -> subtract_range s e ts te) ranges
  in
  let make_chapter ~(start : int) ~(end_ : int) ~(title : string)
      ~(depth : int) ~(prefix : (int * int) list) : chapter option =
    let ranges =
      prefix @ [(max 0 start, min raw_len (max start end_))]
      |> exclude_toc
      |> List.filter (fun (s, e) ->
           let s = max 0 (min raw_len s) and e = max 0 (min raw_len e) in
           e > s)
    in
    let paragraphs = chapter_text_from_ranges ~resolve_image
        ~encoding:info.encoding raw ranges in
    if paragraphs = [] then None
    else Some {
      c_title = (if String.trim title = "" then "Chapter" else title);
      c_paragraphs = paragraphs;
      c_depth = max 0 depth;
      c_is_cover = false;
    }
  in
  let chapters =
    match unique_entries with
    | [] -> []
    | entries ->
        let arr = Array.of_list entries in
        let n = Array.length arr in
        let acc = ref [] in
        for j = 0 to n - 1 do
          let (target, title, depth) = arr.(j) in
          let next_target =
            if j + 1 < n then
              let (nt, _, _) = arr.(j + 1) in nt
            else body_end
          in
          let end_ = min body_end (max target next_target) in
          let prefix =
            if j = 0 && target > body_start then [(body_start, target)] else []
          in
          match make_chapter ~start:target ~end_ ~title ~depth ~prefix with
          | Some ch -> acc := ch :: !acc
          | None -> ()
        done;
        List.rev !acc
  in
  let chapters =
    if chapters <> [] then chapters
    else begin
      (* 回退：按标题或分页符切分正文 *)
      let headings = ref [] in
      for level = 1 to 3 do
        let needle = Printf.sprintf "<h%d" level in
        let pos = ref body_start in
        while !pos < body_end do
          match find_sub_from raw ~start:!pos ~ci:true needle with
          | Some p when p < body_end ->
              let after = p + String.length needle in
              let ok =
                after < raw_len &&
                (is_space raw.[after] || raw.[after] = '>'
                 || raw.[after] = '/')
              in
              if ok then begin
                let close_needle = Printf.sprintf "</h%d" level in
                let close_pos =
                  match find_sub_from raw ~start:after ~ci:true close_needle with
                  | Some c when c < body_end -> c
                  | _ -> min body_end (after + 200)
                in
                let inner = raw_ranges_to_utf8 raw info.encoding
                    [(after, close_pos)] in
                let title =
                  match extract_paragraphs ~resolve_image inner with
                  | p :: _ -> collapse_spaces p.p_text
                  | [] -> ""
                in
                headings := (p, title, level - 1) :: !headings;
                pos := max (p + 1) close_pos
              end else pos := p + 1
          | _ -> pos := body_end
        done
      done;
      let headings =
        List.stable_sort (fun (a, _, _) (b, _, _) -> compare a b)
          (List.rev !headings)
      in
      if headings <> [] then begin
        let arr = Array.of_list headings in
        let n = Array.length arr in
        let acc = ref [] in
        for j = 0 to n - 1 do
          let (target, title, depth) = arr.(j) in
          let end_ =
            if j + 1 < n then let (nt, _, _) = arr.(j + 1) in nt
            else body_end
          in
          let prefix =
            if j = 0 && target > body_start then [(body_start, target)] else []
          in
          match make_chapter ~start:target ~end_:(min body_end end_)
              ~title ~depth ~prefix with
          | Some ch -> acc := ch :: !acc
          | None -> ()
        done;
        List.rev !acc
      end else begin
        let breaks = ref [] in
        let pos = ref body_start in
        while !pos < body_end do
          match find_sub_from raw ~start:!pos ~ci:true "<mbp:pagebreak" with
          | Some p when p < body_end ->
              breaks := p :: !breaks;
              pos := p + 1
          | _ -> pos := body_end
        done;
        let breaks = List.rev !breaks in
        if List.length breaks >= 2 then begin
          let bounds = body_start :: breaks @ [body_end] in
          let rec walk idx = function
            | [] -> []
            | [_] -> []
            | a :: (b :: _ as rest) ->
                let paras = chapter_text_from_ranges ~resolve_image
                    ~encoding:info.encoding raw [(a, b)] in
                let title =
                  match paras with
                  | p :: _ ->
                      let t = collapse_spaces p.p_text in
                      if t <> "" then truncate_utf8_chars t 20
                      else Printf.sprintf "Chapter %d" (idx + 1)
                  | [] -> Printf.sprintf "Chapter %d" (idx + 1)
                in
                let ch =
                  if paras = [] then []
                  else [{ c_title = title; c_paragraphs = paras;
                          c_depth = 0; c_is_cover = false }]
                in
                ch @ walk (idx + 1) rest
          in
          walk 0 bounds
        end else begin
          let title = if doc_title = "" then "Content" else doc_title in
          let prefix =
            if body_start < body_end then [(body_start, body_end)] else []
          in
          match make_chapter ~start:body_start ~end_:body_end ~title ~depth:0
                  ~prefix with
          | Some ch -> [ch]
          | None -> []
        end
      end
    end
  in
  chapters

(* ── KF8 / AZW3 INDX 索引解析 ── *)

let decode_vwi (s : string) (pos : int) : int * int =
  let n = String.length s in
  if pos < 0 || pos >= n then (0, 0)
  else begin
    let rec loop p acc count =
      let b = Char.code s.[p] in
      let acc = (acc lsl 7) lor (b land 0x7f) in
      let count = count + 1 in
      if (b land 0x80) <> 0 || p + 1 >= n || count >= 5 then (acc, count)
      else loop (p + 1) acc count
    in
    loop pos 0 0
  end

let popcount_int x =
  let rec loop v c =
    if v = 0 then c else loop (v land (v - 1)) (c + 1)
  in
  loop x 0

type indx_tag = {
  itag : int;
  inum : int;
  imask : int;
}

type indx_entry = {
  ikey : string;
  itags : (int * int list) list;
}

let tag_values (e : indx_entry) (tag : int) : int list =
  match List.assoc_opt tag e.itags with Some v -> v | None -> []

let tag_first (e : indx_entry) (tag : int) : int option =
  match tag_values e tag with v :: _ -> Some v | [] -> None

let parse_tagx (header : string) : indx_tag list * int =
  let header_len = u32 header 4 in
  let tagx_guess = u32 header 0xb4 in
  let tagx_pos =
    if tagx_guess > 0 && tagx_guess + 12 <= String.length header
       && sub header tagx_guess 4 = "TAGX"
    then tagx_guess
    else header_len
  in
  if tagx_pos < 0 || tagx_pos + 12 > String.length header
     || sub header tagx_pos 4 <> "TAGX"
  then ([], 1)
  else begin
    let total_len = u32 header (tagx_pos + 4) in
    let ctrl_count = u32 header (tagx_pos + 8) in
    let end_pos =
      min (String.length header) (tagx_pos + max 12 (min total_len 4096))
    in
    let pos = ref (tagx_pos + 12) in
    let tags = ref [] in
    let stop = ref false in
    while !pos + 4 <= end_pos && not !stop do
      let tag = u8 header !pos in
      let num = u8 header (!pos + 1) in
      let mask = u8 header (!pos + 2) in
      let eof = u8 header (!pos + 3) in
      if eof <> 0 then stop := true
      else begin
        tags := { itag = tag; inum = num; imask = mask } :: !tags;
        pos := !pos + 4
      end
    done;
    (List.rev !tags, if ctrl_count <= 0 then 1 else ctrl_count)
  end

let parse_entry_tags (tags : indx_tag list) (ctrl_count : int)
    (payload : string) : (int * int list) list =
  let n = String.length payload in
  let ctrl_count = min (max 1 ctrl_count) n in
  let ctrl = Array.init ctrl_count (fun i -> u8 payload i) in
  let pos = ref ctrl_count in
  let ctrl_idx = ref 0 in
  let result = ref [] in
  let shift_value mask value =
    let rec loop m v =
      if m land 1 = 0 then loop (m lsr 1) (v lsr 1) else v
    in
    loop mask (value land mask)
  in
  List.iter (fun t ->
    let c = if !ctrl_idx < ctrl_count then ctrl.(!ctrl_idx) else 0 in
    let value = c land t.imask in
    if value <> 0 then begin
      let vcount, vbytes =
        if value = t.imask then begin
          if popcount_int t.imask > 1 then begin
            let sz, consumed = decode_vwi payload !pos in
            pos := !pos + consumed;
            (None, Some sz)
          end else (Some 1, None)
        end else
          (Some (shift_value t.imask value), None)
      in
      let values = ref [] in
      (match vcount, vbytes with
       | Some count, _ ->
           let total = max 0 (count * t.inum) in
           for _ = 1 to total do
             let v, consumed = decode_vwi payload !pos in
             if consumed <= 0 then pos := n
             else begin
               pos := !pos + consumed;
               values := v :: !values
             end
           done
       | None, Some total_bytes ->
           let consumed_total = ref 0 in
           while !consumed_total < total_bytes && !pos < n do
             let v, consumed = decode_vwi payload !pos in
             if consumed <= 0 then consumed_total := total_bytes
             else begin
               pos := !pos + consumed;
               consumed_total := !consumed_total + consumed;
               values := v :: !values
             end
           done
       | _ -> ());
      result := (t.itag, List.rev !values) :: !result
    end
  ) tags;
  List.rev !result

let parse_cncx_records (records : string list) (encoding : int)
    : (int, string) Hashtbl.t =
  let table = Hashtbl.create 32 in
  List.iteri (fun rec_i raw ->
    let n = String.length raw in
    let pos = ref 0 in
    let base = rec_i * 65536 in
    while !pos < n do
      let length, consumed = decode_vwi raw !pos in
      if consumed <= 0 then pos := n
      else if length <= 0 || !pos + consumed + length > n then
        pos := !pos + consumed
      else begin
        let text =
          decode_bytes encoding (sub raw (!pos + consumed) length)
        in
        Hashtbl.replace table (base + !pos) text;
        pos := !pos + consumed + length
      end
    done
  ) records;
  table

let parse_indx (pdb : pdb) (idx : int) (encoding : int)
    : (indx_entry list * (int, string) Hashtbl.t, string) result =
  if idx < 0 || idx >= num_records pdb then
    Error (Printf.sprintf "Invalid INDX record index %d" idx)
  else
    let header = pdb_record pdb idx in
    if sub header 0 4 <> "INDX" then
      Error (Printf.sprintf "Record %d is not an INDX index" idx)
    else begin
      let data_record_count = u32 header 0x18 in
      let ncncx = u32 header 0x34 in
      let tags, ctrl_count = parse_tagx header in
      let entries = ref [] in
      for r = 0 to data_record_count - 1 do
        let didx = idx + 1 + r in
        if didx < num_records pdb then begin
          let d = pdb_record pdb didx in
          let dlen = String.length d in
          if dlen >= 0xc0 && sub d 0 4 = "INDX" then begin
            let idxt_pos = u32 d 0x14 in
            let entry_count = u32 d 0x18 in
            if idxt_pos >= 0 && idxt_pos + 4 <= dlen
               && sub d idxt_pos 4 = "IDXT" && entry_count > 0 then begin
              let offsets = Array.make (entry_count + 1) idxt_pos in
              let ok = ref true in
              for j = 0 to entry_count - 1 do
                let p = idxt_pos + 4 + 2 * j in
                if p + 2 > dlen then ok := false
                else offsets.(j) <- u16 d p
              done;
              offsets.(entry_count) <- idxt_pos;
              if !ok then
                for j = 0 to entry_count - 1 do
                  let s = offsets.(j) and e = offsets.(j + 1) in
                  if s >= 0 && e > s && e <= dlen then begin
                    let rec_bytes = sub d s (e - s) in
                    let rlen = String.length rec_bytes in
                    let keylen = u8 rec_bytes 0 in
                    if keylen > 0 && 1 + keylen <= rlen then begin
                      let key = sub rec_bytes 1 keylen in
                      let payload =
                        sub rec_bytes (1 + keylen) (rlen - 1 - keylen)
                      in
                      let itags = parse_entry_tags tags ctrl_count payload in
                      entries := { ikey = key; itags } :: !entries
                    end
                  end
                done
            end
          end
        end
      done;
      let cncx_start = idx + 1 + data_record_count in
      let cncx_records =
        List.init ncncx (fun k ->
          let ri = cncx_start + k in
          if ri >= 0 && ri < num_records pdb then pdb_record pdb ri else ""
        )
      in
      let cncx = parse_cncx_records cncx_records encoding in
      Ok (List.rev !entries, cncx)
    end

(* ── KF8 流/骨架/片段重建 ── *)

let find_fdst_record (pdb : pdb) : string option =
  let n = num_records pdb in
  let rec loop i =
    if i >= n then None
    else
      let rec_bytes = pdb_record pdb i in
      if String.length rec_bytes >= 12 && sub rec_bytes 0 4 = "FDST" then
        Some rec_bytes
      else loop (i + 1)
  in
  loop 1

let parse_flows (raw : string) (pdb : pdb) : string option =
  match find_fdst_record pdb with
  | None ->
      if String.length raw > 0 then Some raw else None
  | Some fdst ->
      let nflows = u32 fdst 8 in
      if nflows <= 0 || nflows > 1024 || 12 + nflows * 8 > String.length fdst then
        (if String.length raw > 0 then Some raw else None)
      else begin
        let acc = Buffer.create 65536 in
        let ok = ref true in
        for i = 0 to nflows - 1 do
          let a = u32 fdst (12 + i * 8) in
          let b = u32 fdst (12 + i * 8 + 4) in
          if a < 0 || b < a || b > String.length raw then ok := false
          else if i = 0 then
            (* 主流程必须保持从 0 开始；后续流程（CSS 等）不拼入正文 *)
            Buffer.add_string acc (sub raw a (b - a))
        done;
        if not !ok then None
        else Some (Buffer.contents acc)
      end

let extract_html_title (html : string) : string =
  let find_elem tag =
    let open_pat = "<" ^ tag in
    let close_pat = "</" ^ tag in
    match find_sub_ci html open_pat with
    | None -> None
    | Some p ->
        let after = p + String.length open_pat in
        let valid_open =
          after >= String.length html
          || is_space html.[after] || html.[after] = '>'
          || html.[after] = '/'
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
                    let paras =
                      extract_paragraphs
                        ~resolve_image:(fun _ -> None) inner
                    in
                    let t =
                      match paras with
                      | p :: _ -> collapse_spaces p.p_text
                      | [] -> ""
                    in
                    if t = "" || t = "未知" || t = "Unknown" then None
                    else Some t))
  in
  match find_elem "title" with
  | Some t -> t
  | None ->
      (match find_elem "h1" with
       | Some t -> t
       | None ->
           (match find_elem "h2" with
            | Some t -> t
            | None ->
                (match find_elem "h3" with Some t -> t | None -> "")))

let boundary_ok (s : string) (rel : int) : bool =
  let n = String.length s in
  if rel <= 0 || rel >= n then true
  else begin
    let prev_lt = ref (-1) and prev_gt = ref (-1) in
    for i = rel - 1 downto 0 do
      if !prev_lt < 0 && !prev_gt < 0 then begin
        if s.[i] = '<' then prev_lt := i
        else if s.[i] = '>' then prev_gt := i
      end
    done;
    let next_lt = ref (-1) and next_gt = ref (-1) in
    for i = rel to n - 1 do
      if !next_lt < 0 && !next_gt < 0 then begin
        if s.[i] = '<' then next_lt := i
        else if s.[i] = '>' then next_gt := i
      end
    done;
    let inside_prev = !prev_lt >= 0 && !prev_lt > !prev_gt in
    let inside_next = !next_gt >= 0 && (!next_lt < 0 || !next_gt < !next_lt) in
    not inside_prev && not inside_next
  end

type kf8_skel = {
  s_pos : int;
  s_len : int;
  s_divcnt : int;
}

let parse_kf8_chapters ~(pdb : pdb) ~(info : mobi_info) ~(raw : string)
    ~(resolve_image : (string * string) list -> string option) : chapter list =
  match info.skel_idx, info.div_idx with
  | Some skel_idx, Some div_idx ->
      let skel_entries =
        match parse_indx pdb skel_idx info.encoding with
        | Ok (e, _) -> e
        | Error _ -> []
      in
      let div_entries =
        match parse_indx pdb div_idx info.encoding with
        | Ok (e, _) -> e
        | Error _ -> []
      in
      if skel_entries = [] || div_entries = [] then []
      else begin
        let flow0 =
          match parse_flows raw pdb with Some f -> f | None -> raw
        in
        let skels =
          skel_entries
          |> List.mapi (fun i e ->
               let divcnt =
                 match tag_first e 1 with Some v -> max 0 v | None -> 0
               in
               let pos, len =
                 match tag_values e 6 with
                 | p :: l :: _ -> (p, l)
                 | _ -> (-1, 0)
               in
               let _ = i in
               { s_pos = pos; s_len = len; s_divcnt = divcnt })
          |> Array.of_list
        in
        let divs =
          div_entries
          |> List.map (fun e ->
               let insert_pos =
                 match parse_dec_int e.ikey with Some v -> v | None -> 0
               in
               let len =
                 match tag_values e 6 with _ :: l :: _ -> l | _ -> 0
               in
               (insert_pos, len))
          |> Array.of_list
        in
        let ndiv = Array.length divs in
        let div_skel = Array.make ndiv (-1) in
        let div_offsets = Array.make (Array.length skels) 0 in
        let dp = ref 0 in
        for si = 0 to Array.length skels - 1 do
          div_offsets.(si) <- !dp;
          let cnt = skels.(si).s_divcnt in
          for _ = 1 to cnt do
            if !dp < ndiv then begin
              div_skel.(!dp) <- si;
              incr dp
            end
          done
        done;
        (* NCX 索引：标题/层级 -> 骨架文件（章节） *)
        let title_map : (int, string * int) Hashtbl.t = Hashtbl.create 64 in
        (match info.ncx_idx with
         | Some ncx_idx ->
             (match parse_indx pdb ncx_idx info.encoding with
              | Ok (ncx_entries, cncx) ->
                  List.iter (fun e ->
                    let title =
                      match tag_first e 3 with
                      | Some off ->
                          (match Hashtbl.find_opt cncx off with
                           | Some t -> collapse_spaces t
                           | None -> "")
                      | None -> ""
                    in
                    let depth =
                      match tag_first e 4 with Some d -> max 0 d | None -> 0
                    in
                    let div_index =
                      match tag_values e 6 with d :: _ -> Some d | [] -> None
                    in
                    match div_index, title with
                    | Some di, t when t <> "" && di >= 0 && di < ndiv ->
                        let si = div_skel.(di) in
                        if si >= 0 then begin
                          match Hashtbl.find_opt title_map si with
                          | None -> Hashtbl.replace title_map si (t, depth)
                          | Some (_, old_depth) ->
                              if depth < old_depth then
                                Hashtbl.replace title_map si (t, depth)
                        end
                    | _ -> ()
                  ) ncx_entries
              | Error _ -> ())
         | None -> ());
        let nskel = Array.length skels in
        let chapters = ref [] in
        let flow_len = String.length flow0 in
        for si = 0 to nskel - 1 do
          let sk = skels.(si) in
          if sk.s_pos >= 0 && sk.s_len > 0 && sk.s_pos + sk.s_len <= flow_len then begin
            let cur = ref (sub flow0 sk.s_pos sk.s_len) in
            let frag_ptr = ref (sk.s_pos + sk.s_len) in
            let base_div = div_offsets.(si) in
            for j = 0 to sk.s_divcnt - 1 do
              let di = base_div + j in
              if di < ndiv then begin
                let insert_pos, len = divs.(di) in
                if len > 0 && !frag_ptr >= 0 && !frag_ptr + len <= flow_len then begin
                  let part = sub flow0 !frag_ptr len in
                  frag_ptr := !frag_ptr + len;
                  let cur_s = !cur in
                  let cur_len = String.length cur_s in
                  let rel = insert_pos - sk.s_pos in
                  let pos =
                    if rel >= 0 && rel <= cur_len && boundary_ok cur_s rel then rel
                    else
                      match find_last_sub_ci cur_s "</body" with
                      | Some p -> p
                      | None -> cur_len
                  in
                  let pos = max 0 (min cur_len pos) in
                  cur := String.sub cur_s 0 pos ^ part
                         ^ String.sub cur_s pos (cur_len - pos)
                end
              end
            done;
            let html = decode_bytes info.encoding !cur in
            let paragraphs = extract_paragraphs ~resolve_image html in
            if paragraphs <> [] then begin
              let title, depth =
                match Hashtbl.find_opt title_map si with
                | Some (t, d) -> (t, d)
                | None ->
                    let t = extract_html_title html in
                    let t = if t = "" then Printf.sprintf "Chapter %d" (si + 1) else t in
                    (t, 0)
              in
              chapters := {
                c_title = title;
                c_paragraphs = paragraphs;
                c_depth = depth;
                c_is_cover = false;
              } :: !chapters
            end
          end
        done;
        List.rev !chapters
      end
  | _ -> []

let parse (path : string) : (document, string) result =
  try
    let ic = open_in_bin path in
    let data =
      Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
        let n = in_channel_length ic in
        really_input_string ic n)
    in
    match parse_pdb data with
    | Error e -> Error e
    | Ok pdb ->
        let r0 = pdb_record pdb 0 in
        if String.length r0 < 16 + 24 then Error "Invalid MOBI record 0"
        else if sub r0 16 4 <> "MOBI" then Error "Invalid MOBI header"
        else begin
          let compression = u16 r0 0 in
          let text_records = u16 r0 8 in
          let encryption = u16 r0 12 in
          if encryption <> 0 then
            Error "Encrypted MOBI/AZW files (DRM) are not supported"
          else
            match parse_mobi_info pdb r0 with
            | Error e -> Error e
            | Ok info ->
                match extract_raw_text pdb ~compression ~text_records
                        ~extra_flags:info.extra_flags with
                | Error e -> Error e
                | Ok raw ->
                    let resolve_image = make_image_resolver pdb info in
                    let cover_image = cover_image_of pdb info in
                    let chapters =
                      let kf8_chapters =
                        if info.version >= 8 then
                          parse_kf8_chapters ~pdb ~info ~raw ~resolve_image
                        else []
                      in
                      if kf8_chapters <> [] then kf8_chapters
                      else
                        parse_mobi6_html ~info ~raw ~resolve_image
                          ~doc_title:info.title
                    in
                    let total_chars = sum_chars chapters in
                    Ok {
                      title = info.title;
                      author = info.author;
                      chapters;
                      total_chars;
                      cover_image;
                    }
        end
  with exn -> Error (Printexc.to_string exn)
