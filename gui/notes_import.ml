(** Markdown 笔记/高亮导入：解析导出文件并精确定位到书内文本位置。

    导出格式在原有 Markdown 的基础上增加一行 HTML 注释锚点：
      <!-- lab-anchor kind=highlight page=3 ch=2 s=100 e=125 color=#FFE066 style=highlight -->
    锚点记录稳定的 (章节/页索引, 字节偏移) 与高亮外观。导入时优先验证锚点
    指向的原文与引用一致；旧版导出文件或手动编辑过的文件没有锚点/锚点失效时，
    再按引用文本在书内搜索（兼容空白差异），并按导出页码提示消歧。 *)

type kind = Highlight | Note

type anchor = {
  a_page : int option;
  a_ch : int option;
  a_s : int option;
  a_e : int option;
  a_color : string option;
  a_style : string option;
  a_region : (float * float * float * float) option;
}

type entry = {
  e_kind : kind;
  e_page : int option;
  e_anchor : anchor option;
  e_color : string;
  e_style : string;
  e_quote : string;
  e_content : string;
}

(** 定位结果：r_ch 为章节索引（固定版式为页索引），r_start/r_end 为章节/页文本
    字节偏移；r_end = -1 表示仅页首/页级锚点（没有选区范围）。 *)
type resolved = {
  r_ch : int;
  r_start : int;
  r_end : int;
  r_range : bool;
}

let default_color = "#FFE066"

let starts_with s prefix =
  let ls = String.length s and lp = String.length prefix in
  ls >= lp && String.sub s 0 lp = prefix

let ends_with s suffix =
  let ls = String.length s and lf = String.length suffix in
  ls >= lf && String.sub s (ls - lf) lf = suffix

let contains_sub hay needle =
  let hl = String.length hay and nl = String.length needle in
  if nl = 0 then true
  else if nl > hl then false
  else begin
    let rec loop i =
      if i + nl > hl then false
      else if String.sub hay i nl = needle then true
      else loop (i + 1)
    in
    loop 0
  end

let normalize_newlines (s : string) : string =
  let n = String.length s in
  let b = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if c = '\r' then begin
      Buffer.add_char b '\n';
      if !i + 1 < n && s.[!i + 1] = '\n' then incr i
    end else Buffer.add_char b c;
    incr i
  done;
  Buffer.contents b

let strip_bom s =
  if starts_with s "\xEF\xBB\xBF" then
    String.sub s 3 (String.length s - 3)
  else s

let is_hex_digit c =
  (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

let normalize_color (s : string) : string option =
  let s = String.trim s in
  let s =
    if String.length s > 0 && s.[0] = '#' then s
    else "#" ^ s
  in
  if String.length s = 7
     && s.[0] = '#'
     && String.for_all is_hex_digit (String.sub s 1 6)
  then Some (String.uppercase_ascii s)
  else None

let valid_style (s : string) : bool =
  match s with
  | "highlight" | "underline" | "strikethrough" -> true
  | _ -> false

let split_ws (s : string) : string list =
  let n = String.length s in
  let acc = ref [] in
  let start = ref (-1) in
  let i = ref 0 in
  let flush () =
    if !start >= 0 then begin
      acc := String.sub s !start (!i - !start) :: !acc;
      start := -1
    end
  in
  while !i < n do
    let c = s.[!i] in
    if c = ' ' || c = '\t' || c = '\n' || c = '\r' then flush ()
    else if !start < 0 then start := !i;
    incr i
  done;
  flush ();
  List.rev !acc

let ltrim_ws (s : string) : string =
  let n = String.length s in
  let i = ref 0 in
  while !i < n && (s.[!i] = ' ' || s.[!i] = '\t') do incr i done;
  String.sub s !i (n - !i)

(** 生成导出文件中的隐藏锚点注释行；区域批注额外记录归一化矩形 region=x0,y0,x1,y1 *)
let format_anchor ~(kind : string) ~(page : int) ?ch ?s ?e ?color ?style
    ?(region : (float * float * float * float) option) () : string =
  let parts = ref ["lab-anchor"; "kind=" ^ kind; "page=" ^ string_of_int page] in
  let add k v = parts := !parts @ [k ^ "=" ^ string_of_int v] in
  (match ch with Some v -> add "ch" v | None -> ());
  (match s with Some v -> add "s" v | None -> ());
  (match e with Some v -> add "e" v | None -> ());
  (match color with Some v -> parts := !parts @ ["color=" ^ v] | None -> ());
  (match style with Some v -> parts := !parts @ ["style=" ^ v] | None -> ());
  (match region with
   | Some (x0, y0, x1, y1) ->
       parts := !parts @
         [Printf.sprintf "region=%.6f,%.6f,%.6f,%.6f" x0 y0 x1 y1]
   | None -> ());
  "<!-- " ^ String.concat " " !parts ^ " -->"

(** 解析一行锚点注释；不是 lab-anchor 注释时返回 None *)
let parse_anchor_line (line : string) : anchor option =
  let t = String.trim line in
  let len = String.length t in
  if len >= 7 && starts_with t "<!--" && ends_with t "-->"
     && contains_sub t "lab-anchor"
  then begin
    let inner = String.trim (String.sub t 4 (len - 7)) in
    match split_ws inner with
    | "lab-anchor" :: fields ->
        let page = ref None and ch = ref None and s = ref None and e = ref None in
        let color = ref None and style = ref None and region = ref None in
        let parse_region v =
          match String.split_on_char ',' v with
          | [a; b; c; d] ->
              (match float_of_string_opt a, float_of_string_opt b,
                     float_of_string_opt c, float_of_string_opt d with
               | Some x0, Some y0, Some x1, Some y1
                 when Float.is_finite x0 && Float.is_finite y0
                      && Float.is_finite x1 && Float.is_finite y1 ->
                   let cl p = max 0.0 (min 1.0 p) in
                   let x0 = cl x0 and y0 = cl y0 and x1 = cl x1 and y1 = cl y1 in
                   let x0, x1 = min x0 x1, max x0 x1 in
                   let y0, y1 = min y0 y1, max y0 y1 in
                   if x1 -. x0 >= 0.005 && y1 -. y0 >= 0.005 then
                     Some (x0, y0, x1, y1)
                   else None
               | _ -> None)
          | _ -> None
        in
        List.iter (fun tok ->
          match String.index_opt tok '=' with
          | None -> ()
          | Some idx ->
              let key = String.sub tok 0 idx in
              let v = String.sub tok (idx + 1) (String.length tok - idx - 1) in
              let int_of v = int_of_string_opt v in
              (match key with
               | "page" -> page := int_of v
               | "ch" -> ch := int_of v
               | "s" -> s := int_of v
               | "e" -> e := int_of v
               | "color" -> color := Some v
               | "style" -> style := Some v
               | "region" -> region := parse_region v
               | _ -> ())
        ) fields;
        Some { a_page = !page; a_ch = !ch; a_s = !s; a_e = !e;
               a_color = !color; a_style = !style; a_region = !region }
    | _ -> None
  end else None

let first_uint_opt (s : string) : int option =
  let n = String.length s in
  let rec find i =
    if i >= n then None
    else if s.[i] >= '0' && s.[i] <= '9' then begin
      let j = ref i in
      while !j < n && s.[!j] >= '0' && s.[!j] <= '9' do incr j done;
      int_of_string_opt (String.sub s i (!j - i))
    end else find (i + 1)
  in
  find 0

let parse_section_heading (line : string) : (kind * int option) option =
  if starts_with line "## " then begin
    let rest = String.sub line 3 (String.length line - 3) in
    let lower = String.lowercase_ascii rest in
    let kind =
      if contains_sub rest "高亮" || contains_sub lower "highlight" then
        Some Highlight
      else if contains_sub rest "笔记" || contains_sub lower "note"
              || contains_sub rest "区域" || contains_sub lower "region"
              || contains_sub rest "批注" then
        Some Note
      else None
    in
    match kind with
    | None -> None
    | Some k -> Some (k, first_uint_opt rest)
  end else None

type builder = {
  b_kind : kind;
  b_page : int option;
  mutable b_anchor : anchor option;
  mutable b_quote : string list;
  mutable b_content : string list;
  mutable b_phase : int;  (* 0 = 标题之后，1 = 引用块，2 = 正文 *)
}

(** 解析 Markdown 导出文件（兼容旧版没有锚点的文件）。只返回可导入的完整条目：
    高亮需要引用原文，笔记需要正文内容。 *)
let parse_markdown (raw : string) : entry list =
  let content = normalize_newlines (strip_bom raw) in
  let lines = String.split_on_char '\n' content in
  let entries = ref [] in
  let cur : builder option ref = ref None in
  let flush () =
    match !cur with
    | None -> ()
    | Some b ->
        let quote = String.trim (String.concat "\n" (List.rev b.b_quote)) in
        let body = String.trim (String.concat "\n" (List.rev b.b_content)) in
        let anchor = b.b_anchor in
        let color =
          let c =
            match anchor with
            | Some a -> (match a.a_color with Some c -> normalize_color c | None -> None)
            | None -> None
          in
          match c with Some c -> c | None -> default_color
        in
        let style =
          match anchor with
          | Some a ->
              (match a.a_style with
               | Some s when valid_style s -> s
               | _ -> "highlight")
          | None -> "highlight"
        in
        let keep =
          match b.b_kind with
          | Highlight -> quote <> ""
          | Note -> body <> ""
        in
        if keep then
          entries := {
            e_kind = b.b_kind;
            e_page = b.b_page;
            e_anchor = anchor;
            e_color = color;
            e_style = style;
            e_quote = quote;
            e_content = (match b.b_kind with Note -> body | Highlight -> "");
          } :: !entries;
        cur := None
  in
  List.iter (fun line ->
    match parse_section_heading line with
    | Some (kind, page) ->
        flush ();
        cur := Some {
          b_kind = kind;
          b_page = page;
          b_anchor = None;
          b_quote = [];
          b_content = [];
          b_phase = 0;
        }
    | None ->
        (match !cur with
         | None -> ()
         | Some b ->
             let anchor_line = parse_anchor_line line in
             (match anchor_line with
              | Some a ->
                  if b.b_anchor = None then b.b_anchor <- Some a
              | None ->
                  let trimmed = String.trim line in
                  let l = ltrim_ws line in
                  if String.length l > 0 && l.[0] = '>' then begin
                    if b.b_phase = 2 then
                      b.b_content <- line :: b.b_content
                    else begin
                      let rest = String.sub l 1 (String.length l - 1) in
                      let rest =
                        if String.length rest > 0 && rest.[0] = ' ' then
                          String.sub rest 1 (String.length rest - 1)
                        else rest
                      in
                      b.b_quote <- rest :: b.b_quote;
                      b.b_phase <- 1
                    end
                  end else if trimmed = "" then begin
                    if b.b_phase = 2 then
                      b.b_content <- line :: b.b_content
                  end else begin
                    b.b_phase <- 2;
                    b.b_content <- line :: b.b_content
                  end)
        )
  ) lines;
  flush ();
  List.rev !entries

(** 去掉空格/制表符/换行等 ASCII 空白，返回规范化字符串 *)
let strip_ws (s : string) : string =
  let n = String.length s in
  let b = Buffer.create n in
  for i = 0 to n - 1 do
    match s.[i] with
    | ' ' | '\t' | '\n' | '\r' -> ()
    | c -> Buffer.add_char b c
  done;
  Buffer.contents b

(** 去掉 ASCII 空白并记录每个保留字节在原字符串中的位置 *)
let strip_ws_with_map (s : string) : string * int array =
  let n = String.length s in
  let count = ref 0 in
  for i = 0 to n - 1 do
    match s.[i] with
    | ' ' | '\t' | '\n' | '\r' -> ()
    | _ -> incr count
  done;
  let stripped = Bytes.create !count in
  let map = Array.make !count 0 in
  let k = ref 0 in
  for i = 0 to n - 1 do
    match s.[i] with
    | ' ' | '\t' | '\n' | '\r' -> ()
    | c ->
        Bytes.set stripped !k c;
        map.(!k) <- i;
        incr k
  done;
  (Bytes.unsafe_to_string stripped, map)

let matches_at (hay : string) (needle : string) (j : int) : bool =
  let nl = String.length needle in
  let rec cmp k =
    k >= nl || (hay.[j + k] = needle.[k] && cmp (k + 1))
  in
  cmp 0

(** 按引用原文在书内定位位置。

    [texts] 为章节文本数组（固定版式书籍为逐页文本），[fixed] 区分固定版式；
    [chapter_of_page]/[page_of_anchor] 用于流式书籍页与锚点换算。
    优先验证锚点；失败后先精确搜索，再忽略空白差异搜索，并按导出页码提示
    选择最接近的一次出现。 *)
let resolve_quote ~(texts : string array) ~(fixed : bool)
    ~(chapter_of_page : int -> int)
    ~(page_of_anchor : int -> int -> int option)
    ~(hint_page : int option) ~(anchor : anchor option)
    ~(quote : string) : resolved option =
  let n = Array.length texts in
  let q = String.trim (normalize_newlines quote) in
  if n = 0 || q = "" then None
  else begin
    let stripped_q = strip_ws q in
    let same_text (sub : string) : bool =
      stripped_q <> "" && strip_ws sub = stripped_q
    in
    let anchor_hit =
      match anchor with
      | Some a ->
          (match a.a_ch, a.a_s, a.a_e with
           | Some ch, Some s, Some e
             when ch >= 0 && ch < n && s >= 0 && e > s
                  && e <= String.length texts.(ch) ->
               let sub = String.sub texts.(ch) s (e - s) in
               if same_text sub then
                 Some { r_ch = ch; r_start = s; r_end = e; r_range = true }
               else None
           | _ -> None)
      | None -> None
    in
    match anchor_hit with
    | Some _ as r -> r
    | None ->
        let hint =
          match hint_page with
          | Some p when p >= 1 -> Some p
          | _ -> None
        in
        let order =
          match hint with
          | Some hp ->
              let first =
                if fixed then begin
                  if hp <= n then Some (hp - 1) else None
                end else begin
                  let ch = chapter_of_page (hp - 1) in
                  if ch >= 0 && ch < n then Some ch else None
                end
              in
              let all = List.init n (fun i -> i) in
              (match first with
               | None -> all
               | Some f -> f :: List.filter (fun i -> i <> f) all)
          | None -> List.init n (fun i -> i)
        in
        let score (ch : int) (off : int) : int * int =
          match hint with
          | None -> (1, 0)
          | Some hp ->
              let page1 =
                if fixed then ch + 1
                else match page_of_anchor ch off with Some p -> p + 1 | None -> -1
              in
              if page1 = hp then (0, 0)
              else if page1 < 0 then (2, 0)
              else (1, abs (page1 - hp))
        in
        let best : ((int * int) * resolved) option ref = ref None in
        let perfect = ref false in
        let consider ch s e =
          let sc = score ch s in
          let r = { r_ch = ch; r_start = s; r_end = e; r_range = true } in
          match !best with
          | None ->
              best := Some (sc, r);
              if sc = (0, 0) then perfect := true
          | Some (bsc, _) when sc < bsc ->
              best := Some (sc, r);
              if sc = (0, 0) then perfect := true
          | _ -> ()
        in
        let scan_exact () =
          let needle = q in
          let nl = String.length needle in
          List.iter (fun ch ->
            if not !perfect then begin
              let text = texts.(ch) in
              let tl = String.length text in
              if nl > 0 && nl <= tl then begin
                let rec loop i =
                  if !perfect || i >= tl then ()
                  else
                    match String.index_from_opt text i needle.[0] with
                    | None -> ()
                    | Some j ->
                        if j + nl <= tl && matches_at text needle j then
                          consider ch j (j + nl);
                        if not !perfect then loop (j + 1)
                in
                loop 0
              end
            end
          ) order
        in
        scan_exact ();
        match !best with
        | Some (_, r) -> Some r
        | None ->
            if stripped_q = "" then None
            else begin
              let norm_cache = Array.make n None in
              let norm_text ch =
                match norm_cache.(ch) with
                | Some v -> v
                | None ->
                    let v = strip_ws_with_map texts.(ch) in
                    norm_cache.(ch) <- Some v;
                    v
              in
              let needle = stripped_q in
              let nl = String.length needle in
              List.iter (fun ch ->
                if not !perfect then begin
                  let (text, map) = norm_text ch in
                  let tl = String.length text in
                  if nl > 0 && nl <= tl then begin
                    let rec loop i =
                      if !perfect || i >= tl then ()
                      else
                        match String.index_from_opt text i needle.[0] with
                        | None -> ()
                        | Some j ->
                            if j + nl <= tl && matches_at text needle j then begin
                              let s = map.(j) in
                              let e = map.(j + nl - 1) + 1 in
                              consider ch s e
                            end;
                            if not !perfect then loop (j + 1)
                    in
                    loop 0
                  end
                end
              ) order;
              match !best with
              | Some (_, r) -> Some r
              | None -> None
            end
  end

(** 为没有引用原文的页级笔记定位：优先使用完整锚点，其次按页码提示定位到
    对应页/章节的页首偏移。 *)
let resolve_page_note ~(texts : string array) ~(fixed : bool)
    ~(chapter_of_page : int -> int)
    ~(anchor_of_page : int -> (int * int) option)
    ~(hint_page : int option) ~(anchor : anchor option) : resolved option =
  ignore chapter_of_page;
  let n = Array.length texts in
  if n = 0 then None
  else begin
    let from_anchor =
      match anchor with
      | Some a ->
          (match a.a_ch, a.a_s with
           | Some ch, Some s when ch >= 0 && ch < n ->
               let len = String.length texts.(ch) in
               (match a.a_e with
                | Some e when e > s && e <= len && s >= 0 ->
                    Some { r_ch = ch; r_start = s; r_end = e; r_range = true }
                | _ when s >= 0 && s <= len ->
                    Some { r_ch = ch; r_start = s; r_end = -1; r_range = false }
                | _ -> None)
           | Some ch, None when ch >= 0 && ch < n ->
               Some { r_ch = ch; r_start = 0; r_end = -1; r_range = false }
           | _ -> None)
      | None -> None
    in
    match from_anchor with
    | Some _ as r -> r
    | None ->
        (match hint_page with
         | Some hp when hp >= 1 ->
             if fixed then begin
               if hp <= n then
                 Some { r_ch = hp - 1; r_start = 0; r_end = -1; r_range = false }
               else None
             end else
               (match anchor_of_page (hp - 1) with
                | Some (ch, off) when ch >= 0 && ch < n ->
                    Some { r_ch = ch; r_start = off; r_end = -1; r_range = false }
                | _ -> None)
         | _ -> None)
  end
