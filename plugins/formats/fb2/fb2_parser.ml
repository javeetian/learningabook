(** FB2 / FictionBook 2 XML 解析器。 *)

open Book_format

(* ── 基本工具 ── *)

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
      if code >= 32 || c = '	' then Buffer.add_char buf c
      else Buffer.add_char buf ' ';
      incr i
    end
  done;
  collapse_spaces (Buffer.contents buf)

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

let cp1252_80 = [|
  0x20AC; 0x0081; 0x201A; 0x0192; 0x201E; 0x2026; 0x2020; 0x2021;
  0x02C6; 0x2030; 0x0160; 0x2039; 0x0152; 0x008D; 0x017D; 0x008F;
  0x0090; 0x2018; 0x2019; 0x201C; 0x201D; 0x2022; 0x2013; 0x2014;
  0x02DC; 0x2122; 0x0161; 0x203A; 0x0153; 0x009D; 0x017E; 0x0178;
|]

let cp1251_80 = [|
  0x0402; 0x0403; 0x201A; 0x0453; 0x201E; 0x2026; 0x2020; 0x2021;
  0x20AC; 0x2030; 0x0409; 0x2039; 0x040A; 0x040C; 0x040B; 0x040F;
  0x0452; 0x2018; 0x2019; 0x201C; 0x201D; 0x2022; 0x2013; 0x2014;
  0x0098; 0x2122; 0x0459; 0x203A; 0x045A; 0x045C; 0x045B; 0x045F;
  0x00A0; 0x040E; 0x045E; 0x0408; 0x00A4; 0x0490; 0x00A6; 0x00A7;
  0x0401; 0x00A9; 0x0404; 0x00AB; 0x00AC; 0x00AD; 0x00AE; 0x0407;
  0x00B0; 0x00B1; 0x0406; 0x0456; 0x0491; 0x00B5; 0x00B6; 0x00B7;
  0x0451; 0x2116; 0x0454; 0x00BB; 0x0458; 0x0405; 0x0455; 0x0457;
|]

type encoding = Utf8 | Cp1251 | Cp1252 | Utf16le | Utf16be

let detect_encoding (s : string) : encoding =
  let n = String.length s in
  if n >= 3 && s.[0] = '\xef' && s.[1] = '\xbb' && s.[2] = '\xbf' then Utf8
  else if n >= 2 && s.[0] = '\xff' && s.[1] = '\xfe' then Utf16le
  else if n >= 2 && s.[0] = '\xfe' && s.[1] = '\xff' then Utf16be
  else begin
    let sample = String.lowercase_ascii (sub s 0 (min n 512)) in
    let enc =
      match find_sub_from sample ~ci:true "encoding" with
      | None -> ""
      | Some p ->
          (match String.index_from_opt sample p '=' with
           | None -> ""
           | Some eq ->
               let i = ref (eq + 1) in
               while !i < String.length sample && is_space sample.[!i] do incr i done;
               if !i < String.length sample
                  && (sample.[!i] = '"' || sample.[!i] = '\'') then begin
                 let q = sample.[!i] in
                 incr i;
                 let start = !i in
                 while !i < String.length sample && sample.[!i] <> q do incr i done;
                 String.sub sample start (!i - start)
               end else "")
    in
    if enc = "" || enc = "utf-8" || enc = "utf8" then Utf8
    else if enc = "windows-1251" || enc = "cp1251" || enc = "win-1251"
            || enc = "windows1251" then Cp1251
    else if enc = "windows-1252" || enc = "cp1252" || enc = "iso-8859-1"
            || enc = "latin1" || enc = "iso8859-1" then Cp1252
    else if enc = "utf-16" || enc = "utf-16le" || enc = "unicode" then Utf16le
    else if enc = "utf-16be" then Utf16be
    else Utf8
  end

let decode_cp1251 (s : string) : string =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c ->
    let b = Char.code c in
    let cp =
      if b < 0x80 then b
      else if b <= 0xbf then cp1251_80.(b - 0x80)
      else 0x0410 + (b - 0xc0)
    in
    utf8_add buf cp
  ) s;
  Buffer.contents buf

let decode_single_byte (table_80 : int array) (s : string) : string =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c ->
    let b = Char.code c in
    let cp =
      if b >= 0x80 && b <= 0xbf then table_80.(b - 0x80)
      else if b >= 0xc0 then b
      else b
    in
    utf8_add buf cp
  ) s;
  Buffer.contents buf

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
              let cp = 0x10000 + ((u - 0xd800) lsl 10) + (u2 - 0xdc00) in
              utf8_add buf cp;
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

let decode_bytes (data : string) : string =
  match detect_encoding data with
  | Utf8 ->
      let n = String.length data in
      if n >= 3 && data.[0] = '\xef' && data.[1] = '\xbb' && data.[2] = '\xbf' then
        sub data 3 (n - 3)
      else data
  | Cp1251 -> decode_cp1251 data
  | Cp1252 -> decode_single_byte cp1252_80 data
  | Utf16le -> decode_utf16 ~big_endian:false data
  | Utf16be -> decode_utf16 ~big_endian:true data

(* ── 实体解码 ── *)

let parse_dec_int (s : string) : int option =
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
  let n = String.length s in
  if n = 0 then None
  else begin
    let v = ref 0 and ok = ref true in
    for i = 0 to n - 1 do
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

let decode_entities (s : string) : string =
  let n = String.length s in
  let buf = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if c = '&' then begin
      let max_end = min n (!i + 12) in
      let rec find_semi j =
        if j >= max_end then None
        else if s.[j] = ';' then Some j
        else find_semi (j + 1)
      in
      match find_semi (!i + 1) with
      | None ->
          Buffer.add_char buf '&';
          incr i
      | Some semi ->
          let token = String.sub s (!i + 1) (semi - !i - 1) in
          let next = semi + 1 in
          let decoded =
            if token = "" then None
            else if token.[0] = '#' then begin
              let body = String.sub token 1 (String.length token - 1) in
              if String.length body > 1 && (body.[0] = 'x' || body.[0] = 'X') then
                parse_hex_int (String.sub body 1 (String.length body - 1))
              else parse_dec_int body
            end else
              match String.lowercase_ascii token with
              | "amp" -> Some (Char.code '&')
              | "lt" -> Some (Char.code '<')
              | "gt" -> Some (Char.code '>')
              | "quot" -> Some (Char.code '"')
              | "apos" -> Some (Char.code '\'')
              | "nbsp" -> Some 32
              | _ -> None
          in
          (match decoded with
           | Some cp when cp >= 0 && cp <= 0x10FFFF ->
               utf8_add buf cp;
               i := next
           | _ ->
               Buffer.add_char buf '&';
               incr i)
    end else begin
      Buffer.add_char buf c;
      incr i
    end
  done;
  Buffer.contents buf

(* ── 轻量 XML DOM 解析 ── *)

type xml_node =
  | XElement of string * (string * string) list * xml_node list
  | XText of string

type xml_frame = {
  xf_name : string;
  xf_attrs : (string * string) list;
  mutable xf_children : xml_node list;
}

let local_attr (attrs : (string * string) list) (name : string) : string option =
  let local k =
    match String.index_opt k ':' with
    | Some p -> String.sub k (p + 1) (String.length k - p - 1)
    | None -> k
  in
  let rec find = function
    | [] -> None
    | (k, v) :: rest ->
        if k = name || local k = name then Some v else find rest
  in
  find attrs

let parse_xml (s : string) : xml_node list =
  let n = String.length s in
  let roots = ref [] in
  let stack : xml_frame list ref = ref [] in
  let add_node node =
    match !stack with
    | [] -> roots := node :: !roots
    | f :: _ -> f.xf_children <- node :: f.xf_children
  in
  let finish_frame f =
    add_node (XElement (f.xf_name, f.xf_attrs, List.rev f.xf_children))
  in
  let close_named name =
    let rec loop () =
      match !stack with
      | [] -> ()
      | f :: rest ->
          stack := rest;
          if f.xf_name = name then finish_frame f
          else begin
            finish_frame f;
            loop ()
          end
    in
    loop ()
  in
  let find_tag_end from =
    let i = ref (from + 1) in
    let quote = ref '\000' in
    while !i < n && not (!quote = '\000' && s.[!i] = '>') do
      let c = s.[!i] in
      if !quote <> '\000' then begin
        if c = !quote then quote := '\000'
      end else if c = '"' || c = '\'' then quote := c;
      incr i
    done;
    !i
  in
  let i = ref 0 in
  while !i < n do
    match String.index_from_opt s !i '<' with
    | None ->
        let t = decode_entities (sub s !i (n - !i)) in
        if t <> "" then add_node (XText t);
        i := n
    | Some lt ->
        if lt > !i then begin
          let t = decode_entities (sub s !i (lt - !i)) in
          if t <> "" then add_node (XText t)
        end;
        if lt + 4 <= n && String.sub s lt 4 = "<!--" then begin
          (match find_sub_from s ~start:(lt + 4) "-->" with
           | Some e -> i := e + 3
           | None -> i := n)
        end else if lt + 9 <= n && String.sub s lt 9 = "<![CDATA[" then begin
          (match find_sub_from s ~start:(lt + 9) "]]>" with
           | Some e ->
               let t = String.sub s (lt + 9) (e - lt - 9) in
               if t <> "" then add_node (XText t);
               i := e + 3
           | None ->
               let t = String.sub s (lt + 9) (n - lt - 9) in
               if t <> "" then add_node (XText t);
               i := n)
        end else if lt + 2 <= n && s.[lt + 1] = '?' then begin
          (match find_sub_from s ~start:(lt + 2) "?>" with
           | Some e -> i := e + 2
           | None -> i := n)
        end else if lt + 2 <= n && s.[lt + 1] = '!' then begin
          let gt = find_tag_end lt in
          i := min n (gt + 1)
        end else begin
          let gt = find_tag_end lt in
          if gt >= n then begin
            let t = decode_entities (sub s lt (n - lt)) in
            if t <> "" then add_node (XText t);
            i := n
          end else begin
            let inside = String.sub s (lt + 1) (gt - lt - 1) in
            let ilen = String.length inside in
            if ilen > 0 && inside.[0] = '/' then begin
              let name =
                String.lowercase_ascii (String.trim (String.sub inside 1 (ilen - 1)))
              in
              close_named name;
              i := gt + 1
            end else begin
              let is_self_closing =
                ilen > 0 && inside.[ilen - 1] = '/'
              in
              let body_end = if is_self_closing then ilen - 1 else ilen in
              let j = ref 0 in
              while !j < body_end && is_space inside.[!j] do incr j done;
              let name_start = !j in
              while !j < body_end
                    && (not (is_space inside.[!j]))
                    && inside.[!j] <> '/' && inside.[!j] <> '=' do
                incr j
              done;
              let name =
                String.lowercase_ascii
                  (String.sub inside name_start (!j - name_start))
              in
              let attrs = ref [] in
              while !j < body_end do
                while !j < body_end && is_space inside.[!j] do incr j done;
                if !j < body_end && inside.[!j] = '/' then incr j
                else if !j < body_end then begin
                  let a_start = !j in
                  while !j < body_end
                        && (not (is_space inside.[!j]))
                        && inside.[!j] <> '=' && inside.[!j] <> '/' do
                    incr j
                  done;
                  let aname =
                    String.lowercase_ascii
                      (String.sub inside a_start (!j - a_start))
                  in
                  if aname = "" then incr j
                  else begin
                    while !j < body_end && is_space inside.[!j] do incr j done;
                    let value =
                      if !j < body_end && inside.[!j] = '=' then begin
                        incr j;
                        while !j < body_end && is_space inside.[!j] do incr j done;
                        if !j < body_end
                           && (inside.[!j] = '"' || inside.[!j] = '\'') then begin
                          let q = inside.[!j] in
                          incr j;
                          let vs = !j in
                          while !j < body_end && inside.[!j] <> q do incr j done;
                          let v = String.sub inside vs (!j - vs) in
                          if !j < body_end then incr j;
                          v
                        end else begin
                          let vs = !j in
                          while !j < body_end && not (is_space inside.[!j]) do
                            incr j
                          done;
                          String.sub inside vs (!j - vs)
                        end
                      end else ""
                    in
                    attrs := (aname, decode_entities value) :: !attrs
                  end
                end
              done;
              let attrs = List.rev !attrs in
              if name <> "" then begin
                if is_self_closing then
                  add_node (XElement (name, attrs, []))
                else
                  stack := { xf_name = name; xf_attrs = attrs; xf_children = [] }
                           :: !stack
              end;
              i := gt + 1
            end
          end
        end
  done;
  while !stack <> [] do
    match !stack with
    | [] -> ()
    | f :: rest ->
        stack := rest;
        finish_frame f
  done;
  List.rev !roots

let children_of = function XElement (_, _, ch) -> ch | XText _ -> []

let attr_of = function
  | XElement (_, attrs, _) -> fun name -> local_attr attrs name
  | XText _ -> fun _ -> None

let rec text_content = function
  | XText t -> t
  | XElement (_, _, children) ->
      String.concat "" (List.map text_content children)

let find_child_element name node =
  match node with
  | XText _ -> None
  | XElement (_, _, children) ->
      List.find_map (function
        | XElement (n, _, _) as el when n = name -> Some el
        | _ -> None
      ) children

let find_child_elements name node =
  List.filter (function XElement (n, _, _) -> n = name | _ -> false)
    (children_of node)

let rec find_descendant_element name node =
  match node with
  | XText _ -> None
  | XElement (n, _, children) ->
      if n = name then Some node
      else List.find_map (find_descendant_element name) children

(* ── 编码/图片辅助 ── *)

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

let ext_of_content_type (ct : string) : string option =
  match String.lowercase_ascii (String.trim ct) with
  | "image/jpeg" | "image/jpg" -> Some ".jpg"
  | "image/png" -> Some ".png"
  | "image/gif" -> Some ".gif"
  | "image/bmp" -> Some ".bmp"
  | "image/webp" -> Some ".webp"
  | _ -> None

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

(* ── 段落抽取 ── *)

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

let paragraphs_of_text ~(p_tag : string) (s : string) : paragraph list =
  let s = trim_ws s in
  if s = "" then []
  else
    match only_inline_images s with
    | Some paths when paths <> [] ->
        List.map (fun path ->
          { p_text = block_image_prefix ^ path ^ "\002"; p_tag }
        ) paths
    | _ -> [{ p_text = s; p_tag }]

let resolve_image_attr (binaries : (string, string * string) Hashtbl.t)
    (cache : (string, string option) Hashtbl.t)
    (attrs : (string * string) list) : string option =
  match local_attr attrs "href" with
  | None -> None
  | Some href ->
      let id =
        if String.length href > 0 && href.[0] = '#' then
          String.sub href 1 (String.length href - 1)
        else href
      in
      match Hashtbl.find_opt cache id with
      | Some v -> v
      | None ->
          let v =
            match Hashtbl.find_opt binaries id with
            | Some (ext, bytes) -> temp_image_file bytes ext
            | None -> None
          in
          Hashtbl.replace cache id v;
          v

let inline_text_of_nodes (binaries : (string, string * string) Hashtbl.t)
    (cache : (string, string option) Hashtbl.t) (nodes : xml_node list) : string =
  let buf = Buffer.create 128 in
  let last_space = ref true in
  let add_space () =
    if Buffer.length buf > 0 && not !last_space then begin
      Buffer.add_char buf ' ';
      last_space := true
    end
  in
  let add_plain s =
    String.iter (fun c ->
      if is_space c then add_space ()
      else begin
        Buffer.add_char buf c;
        last_space := false
      end
    ) s
  in
  let rec visit = function
    | XText t -> add_plain t
    | XElement (name, attrs, children) ->
        if name = "image" then begin
          match resolve_image_attr binaries cache attrs with
          | Some path ->
              Buffer.add_string buf (inline_image_prefix ^ path ^ "\002");
              last_space := false
          | None -> ()
        end else if name = "empty-line" then add_space ()
        else if name = "binary" || name = "description" then ()
        else List.iter visit children
  in
  List.iter visit nodes;
  trim_ws (Buffer.contents buf)

let is_inline_container_name = function
  | "p" | "subtitle" | "v" | "text-author" | "date" | "title" | "poem"
  | "stanza" | "epigraph" | "cite" | "annotation" | "table" | "tr" | "td"
  | "th" | "section" | "image" | "empty-line" | "binary" | "description" -> false
  | _ -> true

let collect_blocks (binaries : (string, string * string) Hashtbl.t)
    (cache : (string, string option) Hashtbl.t) (nodes : xml_node list)
    : paragraph list =
  let acc = ref [] in
  let add ps = List.iter (fun p -> acc := p :: !acc) ps in
  let add_text t =
    let t = trim_ws t in
    if t <> "" then add (paragraphs_of_text ~p_tag:"p" t)
  in
  let rec handle = function
    | XText _ -> ()
    | XElement (name, attrs, children) ->
        (match name with
         | "p" | "subtitle" | "v" | "text-author" | "date" ->
             add_text (inline_text_of_nodes binaries cache children)
         | "title" ->
             add_text (inline_text_of_nodes binaries cache children)
         | "image" ->
             (match resolve_image_attr binaries cache attrs with
              | Some path ->
                  add [{ p_text = block_image_prefix ^ path ^ "\002";
                         p_tag = "p" }]
              | None -> ())
         | "poem" | "stanza" | "epigraph" | "cite" | "annotation" ->
             List.iter handle children
         | "table" ->
             List.iter (function
               | XElement ("tr", _, cells) ->
                   let vals =
                     List.filter_map (function
                       | XElement (n, _, cchildren) when n = "td" || n = "th" ->
                           let t = inline_text_of_nodes binaries cache cchildren in
                           if t = "" then None else Some t
                       | _ -> None
                     ) cells
                   in
                   if vals <> [] then
                     add_text (String.concat "  " vals)
               | _ -> ()
             ) children
         | "section" | "binary" | "description" | "empty-line" -> ()
         | _ ->
             if is_inline_container_name name then
               add_text (inline_text_of_nodes binaries cache [XElement (name, attrs, children)])
             else
               List.iter handle children)
  in
  List.iter handle nodes;
  List.rev !acc

let collect_all_blocks (binaries : (string, string * string) Hashtbl.t)
    (cache : (string, string option) Hashtbl.t) (nodes : xml_node list)
    : paragraph list =
  let rec loop = function
    | [] -> []
    | (XElement ("section", _, children)) :: rest ->
        loop children @ loop rest
    | n :: rest ->
        let here = collect_blocks binaries cache [n] in
        here @ loop rest
  in
  loop nodes

(* ── 文档组装 ── *)

let parse (path : string) : (document, string) result =
  try
    let ic = open_in_bin path in
    let raw =
      Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
        really_input_string ic (in_channel_length ic))
    in
    let xml = decode_bytes raw in
    let roots = parse_xml xml in
    let root =
      List.find_opt (function
        | XElement (n, _, _) when n = "fictionbook" -> true
        | _ -> false
      ) roots
    in
    match root with
    | None -> Error "Not a FictionBook 2 (FB2) document (missing FictionBook root)"
    | Some root ->
        let root_children = children_of root in
        (* 1. 解码所有图片 binary，建立 id -> (扩展名, 字节) *)
        let binaries : (string, string * string) Hashtbl.t = Hashtbl.create 32 in
        List.iter (function
          | XElement ("binary", attrs, children) ->
              (match local_attr attrs "id" with
               | None -> ()
               | Some id ->
                   let ct =
                     match local_attr attrs "content-type" with
                     | Some c -> c
                     | None -> ""
                   in
                   let is_image_ct =
                     ct = "" || starts_with (String.lowercase_ascii (String.trim ct)) "image/"
                   in
                   if is_image_ct then begin
                     let b64 = String.concat "" (List.map text_content children) in
                     let bytes = base64_decode b64 in
                     if String.length bytes > 0 then begin
                       let ext =
                         match image_ext_of_bytes bytes with
                         | Some e -> Some e
                         | None -> ext_of_content_type ct
                       in
                       match ext with
                       | Some ext -> Hashtbl.replace binaries id (ext, bytes)
                       | None -> ()
                     end
                   end)
          | _ -> ()
        ) root_children;
        (* 2. description/title-info 元数据 *)
        let description =
          List.find_opt (function
            | XElement (n, _, _) when n = "description" -> true
            | _ -> false
          ) root_children
        in
        let title_info =
          match description with
          | None -> None
          | Some desc ->
              (match find_child_element "title-info" desc with
               | Some ti -> Some ti
               | None -> find_descendant_element "title-info" desc)
        in
        let title =
          match title_info with
          | None -> "Unknown"
          | Some ti ->
              (match find_child_element "book-title" ti with
               | Some el ->
                   let t = collapse_spaces (text_content el) in
                   if t = "" then "Unknown" else t
               | None -> "Unknown")
        in
        let authors =
          match title_info with
          | None -> []
          | Some ti ->
              List.filter_map (fun author ->
                let parts =
                  ["first-name"; "middle-name"; "last-name"; "nickname"]
                  |> List.filter_map (fun field ->
                       match find_child_element field author with
                       | Some el ->
                           let t = collapse_spaces (text_content el) in
                           if t = "" then None else Some t
                       | None -> None)
                in
                if parts = [] then None else Some (String.concat " " parts)
              ) (find_child_elements "author" ti)
        in
        let author =
          if authors = [] then "Unknown" else String.concat ", " authors
        in
        let cover_image =
          match title_info with
          | None -> None
          | Some ti ->
              (match find_child_element "coverpage" ti with
               | None -> None
               | Some cp ->
                   (match find_descendant_element "image" cp with
                    | None -> None
                    | Some img ->
                        (match attr_of img "href" with
                         | None -> None
                         | Some href ->
                             let id =
                               if String.length href > 0 && href.[0] = '#' then
                                 String.sub href 1 (String.length href - 1)
                               else href
                             in
                             Hashtbl.find_opt binaries id)))
        in
        (* 3. 解析 body 章节 *)
        let bodies =
          List.filter (function
            | XElement (n, _, _) when n = "body" -> true
            | _ -> false
          ) root_children
        in
        let cache : (string, string option) Hashtbl.t = Hashtbl.create 32 in
        let chapters = ref [] in
        let counter = ref 0 in
        let add_chapter title depth paragraphs =
          if paragraphs <> [] then begin
            let title =
              let t = collapse_spaces title in
              if t <> "" then t
              else begin
                let plain_paras =
                  List.filter_map (fun p ->
                    let t = sanitize_plain_title p.p_text in
                    if t = "" then None else Some t
                  ) paragraphs
                in
                let from_text =
                  match plain_paras with
                  | [] -> ""
                  | first :: rest ->
                      let is_digit_prefix =
                        let len = String.length first in
                        len > 0 && len <= 8 &&
                        let all_ok = ref true and has_digit = ref false in
                        String.iter (fun c ->
                          if c >= '0' && c <= '9' then has_digit := true
                          else if c <> '.' && c <> ' ' && c <> ':' && c <> '-'
                          then all_ok := false
                        ) first;
                        !all_ok && !has_digit
                      in
                      let is_part_prefix =
                        starts_with first "第" && String.length first <= 12
                      in
                      let title =
                        if is_digit_prefix || is_part_prefix then
                          match rest with
                          | second :: _ when String.length second <= 60 ->
                              first ^ " " ^ second
                          | _ -> first
                        else first
                      in
                      truncate_utf8_chars title 30
                in
                if from_text <> "" then from_text
                else begin
                  incr counter;
                  Printf.sprintf "Chapter %d" !counter
                end
              end
            in
            chapters := {
              c_title = title;
              c_paragraphs = paragraphs;
              c_depth = max 0 depth;
              c_is_cover = false;
            } :: !chapters
          end
        in
        let title_text_of_node node =
          let children = children_of node in
          let t = inline_text_of_nodes binaries cache children in
          sanitize_plain_title t
        in
        let title_of_nodes title_nodes =
          title_nodes
          |> List.filter_map (fun tn ->
               let t = title_text_of_node tn in
               if t = "" then None else Some t)
          |> String.concat " "
        in
        let rec process_section depth node =
          match node with
          | XElement ("section", _, children) ->
              let title_nodes =
                List.filter (function
                  | XElement (n, _, _) when n = "title" -> true | _ -> false
                ) children
              in
              let nested =
                List.filter (function
                  | XElement (n, _, _) when n = "section" -> true | _ -> false
                ) children
              in
              let content_nodes =
                List.filter (function
                  | XElement (n, _, _) when n = "title" || n = "section" -> false
                  | _ -> true
                ) children
              in
              let title = title_of_nodes title_nodes in
              let content = collect_blocks binaries cache content_nodes in
              let paras =
                if title <> "" then
                  paragraphs_of_text ~p_tag:"p" title @ content
                else content
              in
              add_chapter title depth paras;
              List.iter (process_section (depth + 1)) nested
          | _ -> ()
        in
        (match bodies with
         | [] -> ()
         | main_body :: rest_bodies ->
             let main_children = children_of main_body in
             let title_nodes =
               List.filter (function
                 | XElement ("title", _, _) -> true | _ -> false
               ) main_children
             in
             let main_title = title_of_nodes title_nodes in
             let sections =
               List.filter (function
                 | XElement ("section", _, _) -> true | _ -> false
               ) main_children
             in
             let direct_nodes =
               List.filter (function
                 | XElement ("title", _, _) | XElement ("section", _, _) -> false
                 | _ -> true
               ) main_children
             in
             if sections <> [] then begin
               let direct_paras = collect_blocks binaries cache direct_nodes in
               if direct_paras <> [] then
                 add_chapter (if main_title <> "" then main_title else title)
                   0 direct_paras;
               List.iter (process_section 0) sections
             end else begin
               let paras = collect_blocks binaries cache direct_nodes in
               add_chapter (if main_title <> "" then main_title else title)
                 0 paras
             end;
             List.iter (fun body ->
               let children = children_of body in
               let body_title_nodes =
                 List.filter (function
                   | XElement ("title", _, _) -> true | _ -> false
                 ) children
               in
               let body_title = title_of_nodes body_title_nodes in
               let body_name =
                 match attr_of body "name" with Some n -> String.trim n | None -> ""
               in
               let paras = collect_all_blocks binaries cache children in
               let chapter_title =
                 if body_title <> "" then body_title
                 else if body_name <> "" then body_name
                 else "Appendix"
               in
               add_chapter chapter_title 0 paras
             ) rest_bodies);
        let chapters = List.rev !chapters in
        if chapters = [] then Error "FB2 document contains no readable text"
        else begin
          let total_chars =
            List.fold_left (fun acc ch ->
              List.fold_left (fun a p -> a + String.length p.p_text) acc
                ch.c_paragraphs
            ) 0 chapters
          in
          Ok { title; author; chapters; total_chars; cover_image }
        end
  with exn -> Error (Printexc.to_string exn)
