(** 全文搜索静态功能插件：向 Reader 读取章节/固定页文本并执行子串搜索。
    GUI 通过 Kernel.request kernel "Search" "search:<hex_query>" 查询，
    返回 JSON：{"query":"...","total":N,"results":[{"chapter":c,"start":s,
    "end":e,"snippet":"..."}]}。固定版式文档的 chapter 为 0-based 页索引，
    流式文档的 chapter 为章节索引，偏移均为对应文本的 UTF-8 字节偏移。 *)

open Plugin_intf

type state = {
  mutable kernel : Kernel.t option;
  mutable texts : (string * string) array option; (* (原文, 小写副本) *)
}

let st = {
  kernel = None;
  texts = None;
}

let max_results = 200

let name = "Search"
let version = "0.1.0"
let description = "Full-text search static feature plugin"
let name_key = None
let description_key = Some "plugin.kernel.search.desc"

(** 注入内核引用 —— 由 main.ml 在注册前调用，用于向 Reader 请求文本 *)
let set_kernel (k : Kernel.t) = st.kernel <- Some k

let clear_cache () = st.texts <- None

(* ── 生命周期 ── *)

let on_load (_ctx : context) = clear_cache ()

let on_unload () =
  clear_cache ();
  st.kernel <- None

let on_book_open (_book : book_handle) = clear_cache ()

let on_page_change (_page : page_number) = ()

let on_text_select (_text : string) (_start : int) (_end : int) = ()

let on_app_close () = ()

(* ── UI 贡献点：搜索面板由 GUI 主窗口提供 ── *)

let sidebar_widget (_ctx : context) : Bogue.Layout.t option = None

let toolbar_buttons () : (string * (unit -> unit)) list = []

let menu_items () : (string * (unit -> unit)) list = []

(* ── 文本缓存与搜索 ── *)

let get_texts () : (string * string) array =
  match st.texts with
  | Some arr -> arr
  | None ->
      let arr =
        match st.kernel with
        | None -> [||]
        | Some k ->
            (match Kernel.request k "Reader" "get_chapter_texts" with
             | Some raw when raw <> "" ->
                 String.split_on_char '\x00' raw
                 |> List.map (fun s -> (s, String.lowercase_ascii s))
                 |> Array.of_list
             | _ -> [||])
      in
      st.texts <- Some arr;
      arr

let utf8_prev (s : string) (pos : int) : int =
  let p = ref (max 0 (min (String.length s) pos)) in
  if !p > 0 then decr p;
  while !p > 0 && (Char.code s.[!p] land 0xC0) = 0x80 do decr p done;
  !p

let utf8_next (s : string) (pos : int) : int =
  let n = String.length s in
  let p = ref (max 0 (min n pos)) in
  if !p < n then begin
    incr p;
    while !p < n && (Char.code s.[!p] land 0xC0) = 0x80 do incr p done
  end;
  !p

let normalize_spaces (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let last_space = ref true in
  String.iter (fun c ->
    match c with
    | ' ' | '\n' | '\r' | '\t' ->
        if not !last_space then begin
          Buffer.add_char buf ' ';
          last_space := true
        end
    | _ ->
        Buffer.add_char buf c;
        last_space := false
  ) s;
  String.trim (Buffer.contents buf)

let snippet_for (text : string) (start_off : int) (end_off : int) : string =
  let n = String.length text in
  let pre = ref (max 0 (min n start_off)) in
  let k = ref 0 in
  while !pre > 0 && !k < 18 do
    pre := utf8_prev text !pre;
    incr k
  done;
  let post = ref (max 0 (min n end_off)) in
  let k = ref 0 in
  while !post < n && !k < 32 do
    post := utf8_next text !post;
    incr k
  done;
  let raw = String.sub text !pre (!post - !pre) in
  (if !pre > 0 then "…" else "")
  ^ normalize_spaces raw
  ^ (if !post < n then "…" else "")

type match_result = {
  r_chapter : int;
  r_start : int;
  r_end : int;
  r_snippet : string;
}

let match_at (s : string) (pos : int) (q : string) : bool =
  let m = String.length q in
  let rec loop k = k >= m || (s.[pos + k] = q.[k] && loop (k + 1)) in
  loop 0

let find_matches (q : string) : int * match_result list =
  let texts = get_texts () in
  let ql = String.lowercase_ascii q in
  let m = String.length ql in
  if m = 0 then (0, [])
  else begin
    let total = ref 0 in
    let acc = ref [] in
    let out_count = ref 0 in
    let nchap = Array.length texts in
    for ch = 0 to nchap - 1 do
      let orig, lower = texts.(ch) in
      let n = String.length lower in
      let i = ref 0 in
      while !i + m <= n do
        if lower.[!i] = ql.[0] && match_at lower !i ql then begin
          incr total;
          if !out_count < max_results then begin
            let snippet = snippet_for orig !i (!i + m) in
            acc := {
              r_chapter = ch;
              r_start = !i;
              r_end = !i + m;
              r_snippet = snippet;
            } :: !acc;
            incr out_count
          end;
          i := !i + m
        end else
          incr i
      done
    done;
    (!total, List.rev !acc)
  end

let search_json (q : string) : string =
  let q = String.trim q in
  let total, results = find_matches q in
  Yojson.Basic.to_string
    (`Assoc [
       ("query", `String q);
       ("total", `Int total);
       ("results",
        `List (List.map (fun r ->
          `Assoc [
            ("chapter", `Int r.r_chapter);
            ("start", `Int r.r_start);
            ("end", `Int r.r_end);
            ("snippet", `String r.r_snippet);
          ]) results));
     ])

let hex_val c =
  match c with
  | '0' .. '9' -> Char.code c - Char.code '0'
  | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
  | _ -> -1

let hex_decode (s : string) : string =
  let n = String.length s in
  let buf = Buffer.create (n / 2) in
  let i = ref 0 in
  while !i + 1 < n do
    let hi = hex_val s.[!i] and lo = hex_val s.[!i + 1] in
    if hi >= 0 && lo >= 0 then
      Buffer.add_char buf (Char.chr ((hi lsl 4) lor lo));
    i := !i + 2
  done;
  Buffer.contents buf

(* ── 插件请求 ── *)

let handle_request (req : string) : string option =
  match String.split_on_char ':' req with
  | ["search"; hex_query] -> Some (search_json (hex_decode hex_query))
  | _ -> None
