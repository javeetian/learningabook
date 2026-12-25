open Plugin_intf
open Book_format

type state = {
  mutable db : Db.t option;
  mutable doc : document option;
  mutable fixed_doc : fixed_document option;
  mutable highlights : Db.highlight list;
  mutable current_color : string;
  mutable book_id : string;
  mutable current_page : int;
  mutable ctx : context option;
  mutable pages : string list;  (* 简单分页：每页一段文本 *)
  mutable chapter_pages : (string * int * int) list;  (* (章节标题, 起始页码, 深度) *)
  mutable cover_image_path : string option;  (* 封面图片临时文件路径 *)
  mutable cover_chapter_index : int option;  (* 封面所在章节索引 *)
  mutable cover_front_page : bool;  (* 封面作为第一章前的一页插入（无独立封面章节时） *)
  mutable fixed_cache_dir : string option;  (* 固定版式页面图片临时缓存目录 *)
  mutable fixed_cache : (string, string) Hashtbl.t;  (* key -> 临时图片路径 *)
  mutable fixed_cache_order : string list;  (* LRU 顺序，最多保留一定数量 *)
  mutable fixed_layout_cache : (int * fixed_text_layout) option;
  mutable fixed_text_cache : (int, string) Hashtbl.t;  (* 按页惰性读取的文本层缓存 *)
  mutable fixed_text_cache_order : int list;           (* 最近使用顺序，LRU 淘汰 *)
  mutable current_format : string;  (* 当前书籍扩展名（小写、无点），如 "pdf"/"cbz" *)
  mutable pending_password : string option;  (* 下一次打开加密文档时使用 *)
  mutable last_open_error : string;           (* 最近一次打开错误（供 GUI 判断） *)
  (* 当前书籍完整元数据快照；ctx.current_book 会被 Kernel 在 on_book_open 前更新，
     保存旧书缓存时必须使用这里的元数据 *) 
  mutable current_book_meta : book_handle option;
}

let st = {
  db = None;
  doc = None;
  fixed_doc = None;
  highlights = [];
  current_color = "#FFFF00";
  book_id = "";
  current_page = 1;
  ctx = None;
  pages = [];
  chapter_pages = [];
  cover_image_path = None;
  cover_chapter_index = None;
  cover_front_page = false;
  fixed_cache_dir = None;
  fixed_cache = Hashtbl.create 32;
  fixed_cache_order = [];
  fixed_layout_cache = None;
  fixed_text_cache = Hashtbl.create 32;
  fixed_text_cache_order = [];
  current_format = "";
  pending_password = None;
  last_open_error = "";
  current_book_meta = None;
}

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

let contains_sub (hay : string) (needle : string) : bool =
  let n = String.length hay and m = String.length needle in
  if m = 0 then true
  else
    let rec loop i =
      if i + m > n then false
      else if String.sub hay i m = needle then true
      else loop (i + 1)
    in
    loop 0

let fixed_cache_max = 24
let fixed_text_cache_max = 64

let rec remove_tree path =
  try
    if Sys.file_exists path then begin
      if Sys.is_directory path then begin
        Array.iter (fun name ->
          if name <> "." && name <> ".." then
            remove_tree (Filename.concat path name)
        ) (Sys.readdir path);
        (try Unix.rmdir path with _ -> ())
      end else
        (try Sys.remove path with _ -> ())
    end
  with _ -> ()

let close_fixed_document () =
  (match st.fixed_doc with
   | Some fd -> (try fd.fd_close () with _ -> ())
   | None -> ());
  st.fixed_doc <- None;
  Hashtbl.clear st.fixed_cache;
  st.fixed_cache_order <- [];
  st.fixed_layout_cache <- None;
  Hashtbl.clear st.fixed_text_cache;
  st.fixed_text_cache_order <- [];
  (match st.fixed_cache_dir with
   | Some dir -> remove_tree dir; st.fixed_cache_dir <- None
   | None -> ())

(** ── 已打开书籍缓存（多标签切换时避免重复解析/重渲染） ── *)
type cached_book_state = {
  cb_book : book_handle option;
  cb_doc : document option;
  cb_fixed_doc : fixed_document option;
  cb_pages : string list;
  cb_chapter_pages : (string * int * int) list;
  cb_cover_image_path : string option;
  cb_cover_chapter_index : int option;
  cb_cover_front_page : bool;
  cb_fixed_cache_dir : string option;
  cb_fixed_cache : (string, string) Hashtbl.t;
  cb_fixed_cache_order : string list;
  cb_fixed_layout_cache : (int * fixed_text_layout) option;
  cb_fixed_text_cache : (int, string) Hashtbl.t;
  cb_fixed_text_cache_order : int list;
}

let book_cache : (string, cached_book_state) Hashtbl.t = Hashtbl.create 8
let book_cache_order : string list ref = ref []
let book_cache_max = 4

let remove_file_opt = function
  | Some p -> (try Sys.remove p with _ -> ())
  | None -> ()

let close_cached_state (cs : cached_book_state) =
  (match cs.cb_fixed_doc with
   | Some fd -> (try fd.fd_close () with _ -> ())
   | None -> ());
  (match cs.cb_fixed_cache_dir with
   | Some dir -> remove_tree dir
   | None -> ());
  remove_file_opt cs.cb_cover_image_path

let save_current_state_to_cache () =
  if st.book_id <> "" && (st.doc <> None || st.fixed_doc <> None) then begin
    let cs = {
      cb_book = st.current_book_meta;
      cb_doc = st.doc;
      cb_fixed_doc = st.fixed_doc;
      cb_pages = st.pages;
      cb_chapter_pages = st.chapter_pages;
      cb_cover_image_path = st.cover_image_path;
      cb_cover_chapter_index = st.cover_chapter_index;
      cb_cover_front_page = st.cover_front_page;
      cb_fixed_cache_dir = st.fixed_cache_dir;
      cb_fixed_cache = st.fixed_cache;
      cb_fixed_cache_order = st.fixed_cache_order;
      cb_fixed_layout_cache = st.fixed_layout_cache;
      cb_fixed_text_cache = st.fixed_text_cache;
      cb_fixed_text_cache_order = st.fixed_text_cache_order;
    } in
    let key = st.book_id in
    Hashtbl.replace book_cache key cs;
    let order =
      key :: List.filter (fun k -> k <> key) !book_cache_order
    in
    book_cache_order := order
  end

let trim_book_cache () =
  let rec trim keys =
    if List.length keys > book_cache_max then
      match List.rev keys with
      | oldest :: rest_rev ->
          (match Hashtbl.find_opt book_cache oldest with
           | Some old -> close_cached_state old
           | None -> ());
          Hashtbl.remove book_cache oldest;
          trim (List.rev rest_rev)
      | [] -> []
    else keys
  in
  book_cache_order := trim !book_cache_order

let detach_current_state_for_open () =
  save_current_state_to_cache ();
  st.doc <- None;
  st.fixed_doc <- None;
  st.pages <- [];
  st.chapter_pages <- [];
  st.cover_image_path <- None;
  st.cover_chapter_index <- None;
  st.cover_front_page <- false;
  st.fixed_cache_dir <- None;
  st.fixed_cache <- Hashtbl.create 32;
  st.fixed_cache_order <- [];
  st.fixed_layout_cache <- None;
  st.fixed_text_cache <- Hashtbl.create 32;
  st.fixed_text_cache_order <- [];
  st.book_id <- "";
  st.current_book_meta <- None

let restore_cached_state (book : book_handle) (cs : cached_book_state) =
  let key = book.id in
  Hashtbl.remove book_cache key;
  book_cache_order := List.filter (fun k -> k <> key) !book_cache_order;
  st.doc <- cs.cb_doc;
  st.fixed_doc <- cs.cb_fixed_doc;
  st.pages <- cs.cb_pages;
  st.chapter_pages <- cs.cb_chapter_pages;
  st.cover_image_path <- cs.cb_cover_image_path;
  st.cover_chapter_index <- cs.cb_cover_chapter_index;
  st.cover_front_page <- cs.cb_cover_front_page;
  st.fixed_cache_dir <- cs.cb_fixed_cache_dir;
  st.fixed_cache <- cs.cb_fixed_cache;
  st.fixed_cache_order <- cs.cb_fixed_cache_order;
  st.fixed_layout_cache <- cs.cb_fixed_layout_cache;
  st.fixed_text_cache <- cs.cb_fixed_text_cache;
  st.fixed_text_cache_order <- cs.cb_fixed_text_cache_order;
  let meta = match cs.cb_book with Some _ as b -> b | None -> Some book in
  st.current_book_meta <- meta;
  (match st.ctx with
   | Some ctx -> ctx.Plugin_intf.current_book <- meta
   | None -> ());
  st.current_page <- 1;
  let page_count =
    match st.fixed_doc with
    | Some fd -> Array.length fd.fd_pages
    | None -> List.length st.pages
  in
  (match st.db with
   | Some db ->
       let last_page = Db.get_progress db st.book_id in
       if last_page > 1 then
         st.current_page <- min last_page (max 1 page_count)
   | None -> ());
  st.pending_password <- None;
  st.last_open_error <- "";
  Printf.eprintf "[Reader] cache hit: %s (pages=%d)\n%!"
    book.file_path page_count

(** 简单分页：每 ~8000 字符或 ~100 段切一页，同时记录章节起始页码 *)
let repaginate () =
  match st.doc with
  | None ->
      st.pages <- [];
      st.chapter_pages <- []
  | Some doc ->
      let pages = ref [] in
      let buf = ref [] in
      let chars = ref 0 in
      let chapter_pages = ref [] in
      let push () =
        if !buf <> [] then begin
          pages := String.concat "\n\n" (List.rev !buf) :: !pages;
          buf := [];
          chars := 0
        end
      in
      List.iter (fun ch ->
        chapter_pages := (ch.c_title, List.length !pages + 1, ch.c_depth) :: !chapter_pages;
        List.iter (fun p ->
          let text = p.p_text in
          let len = String.length text in
          if !chars + len > 8000 && !buf <> [] then push ();
          buf := text :: !buf;
          chars := !chars + len;
          if List.length !buf >= 100 then push ()
        ) ch.c_paragraphs;
        push ()  (* 章节之间强制分页 *)
      ) doc.chapters;
      push ();
      st.pages <- List.rev !pages;
      st.chapter_pages <- List.rev !chapter_pages;
      (match st.ctx with
       | Some ctx ->
           (match ctx.Plugin_intf.current_book with
            | Some book ->
                ctx.Plugin_intf.current_book <- Some
                  { book with Plugin_intf.total_pages = List.length !pages }
            | None -> ())
       | None -> ());
      st.current_page <- min st.current_page (max 1 (List.length !pages))

let page_count () =
  match st.fixed_doc with
  | Some fd -> Array.length fd.fd_pages
  | None -> List.length st.pages

let touch_fixed_text_cache (idx : int) : unit =
  st.fixed_text_cache_order <-
    idx :: List.filter (fun k -> k <> idx) st.fixed_text_cache_order;
  let rec trim keys =
    if List.length keys > fixed_text_cache_max then
      match List.rev keys with
      | oldest :: rest_rev ->
          Hashtbl.remove st.fixed_text_cache oldest;
          trim (List.rev rest_rev)
      | [] -> []
    else keys
  in
  st.fixed_text_cache_order <- trim st.fixed_text_cache_order

(** 惰性读取固定版式第 [idx] 页（0-based）文本层：
    优先使用内联 fp_text（CBZ/CBR 或兼容实现），否则调用 fd_page_text 并按 LRU 缓存 *)
let get_fixed_page_text_lazy (idx : int) : string =
  match st.fixed_doc with
  | None -> ""
  | Some fd ->
      let n = Array.length fd.fd_pages in
      if n = 0 then ""
      else begin
        let idx = max 0 (min (n - 1) idx) in
        let inline = fd.fd_pages.(idx).fp_text in
        if inline <> "" then inline
        else
          match Hashtbl.find_opt st.fixed_text_cache idx with
          | Some text ->
              touch_fixed_text_cache idx;
              text
          | None ->
              let t0 = Unix.gettimeofday () in
              let text =
                match fd.fd_page_text with
                | Some fn ->
                    (match fn ~page:idx with
                     | Ok t -> t
                     | Error msg ->
                         Printf.eprintf "[Reader] fixed page text %d failed: %s\n%!"
                           (idx + 1) msg;
                         "")
                | None -> ""
              in
              if fd.fd_page_text <> None then
                Printf.eprintf
                  "[Reader] fixed page text %d lazy: %.3fs (len=%d)\n%!"
                  (idx + 1) (Unix.gettimeofday () -. t0) (String.length text);
              Hashtbl.replace st.fixed_text_cache idx text;
              touch_fixed_text_cache idx;
              text
      end

let get_page_text page_num =
  match st.fixed_doc with
  | Some fd ->
      let n = Array.length fd.fd_pages in
      if n = 0 then ""
      else
        let idx = max 0 (min (n - 1) (page_num - 1)) in
        get_fixed_page_text_lazy idx
  | None ->
      (match List.nth_opt st.pages (page_num - 1) with
       | Some t -> t
       | None -> "(empty page)")

let set_db (db : Db.t) = st.db <- Some db

let name = "Reader"
let version = "0.1.0"
let description = "Book reader core plugin (format-agnostic)"
let name_key = None
let description_key = Some "plugin.kernel.reader.desc"

(* ── Lifecycle ── *)

let on_load (ctx : context) = st.ctx <- Some ctx

let remove_cover_temp_file () =
  (match st.cover_image_path with
   | Some p -> (try Sys.remove p with _ -> ())
   | None -> ());
  st.cover_image_path <- None;
  st.cover_chapter_index <- None;
  st.cover_front_page <- false

let on_unload () =
  remove_cover_temp_file ();
  close_fixed_document ();
  Hashtbl.iter (fun _ cs -> close_cached_state cs) book_cache;
  Hashtbl.clear book_cache;
  book_cache_order := [];
  st.doc <- None;
  st.pages <- [];
  st.chapter_pages <- [];
  st.highlights <- [];
  st.book_id <- "";
  st.ctx <- None

let write_cover_image (book_id : string) (cover : (string * string) option) =
  match cover with
  | None -> None
  | Some (ext, data) ->
      (try
         let path =
           Filename.concat (Filename.get_temp_dir_name ())
             (Printf.sprintf "learningabook_cover_%s_%d%s"
                book_id (Unix.getpid ()) ext)
         in
         let oc = open_out_bin path in
         output_string oc data;
         close_out oc;
         Some path
       with _ -> None)

let open_reflow_document (book : book_handle) (doc : document) (t0 : float) =
  let t1 = Unix.gettimeofday () in
  Printf.eprintf "[Reader] Book_format.parse_file: %.3fs\n%!" (t1 -. t0);
  st.doc <- Some doc;
  st.cover_image_path <- write_cover_image book.id doc.cover_image;
  let rec find_cover i = function
    | [] -> None
    | ch :: rest ->
        if ch.c_is_cover then Some i else find_cover (i + 1) rest
  in
  st.cover_chapter_index <-
    (match st.cover_image_path with
     | Some _ -> find_cover 0 doc.chapters
     | None -> None);
  (* 封面图片存在但没有对应的独立封面章节（例如封面 XHTML 在目录首个章节之前
     被跳过，或只有 OPF cover 元数据）时，把它作为第一章前的一页显示 *)
  st.cover_front_page <-
    (st.cover_image_path <> None
     && st.cover_chapter_index = None
     && doc.chapters <> []);
  repaginate ();
  let t2 = Unix.gettimeofday () in
  Printf.eprintf "[Reader] repaginate: %.3fs (total %.3fs)\n%!" (t2 -. t1) (t2 -. t0);
  let total_pages =
    match st.ctx with
    | Some ctx ->
        (match ctx.Plugin_intf.current_book with
         | Some b -> b.Plugin_intf.total_pages
         | None -> 1)
    | None -> 1
  in
  let meta = {
    book with
    Plugin_intf.title = doc.title;
    Plugin_intf.author = doc.author;
    Plugin_intf.total_pages = total_pages
  } in
  st.current_book_meta <- Some meta;
  (match st.ctx with
   | Some ctx -> ctx.Plugin_intf.current_book <- Some meta
   | None -> ());
  (match st.db with
   | Some db ->
       let last_page = Db.get_progress db book.id in
       if last_page > 1 then
         st.current_page <- last_page
   | None -> ())

let open_fixed_document (book : book_handle) (fd : fixed_document) (t0 : float) =
  let n = Array.length fd.fd_pages in
  st.fixed_doc <- Some fd;
  st.doc <- None;
  st.pages <- [];
  st.cover_image_path <- None;
  st.cover_chapter_index <- None;
  st.cover_front_page <- false;
  st.chapter_pages <-
    List.filter_map (fun (e : fixed_outline_entry) ->
      if e.fo_page >= 0 && e.fo_page < n then
        Some (e.fo_title, e.fo_page + 1, e.fo_depth)
      else None
    ) fd.fd_outline;
  let dir = Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "learningabook_fixed_%s_%d" book.id (Unix.getpid ())) in
  remove_tree dir;
  (try Unix.mkdir dir 0o755 with _ -> ());
  st.fixed_cache_dir <- Some dir;
  Hashtbl.clear st.fixed_cache;
  st.fixed_cache_order <- [];
  st.fixed_layout_cache <- None;
  Hashtbl.clear st.fixed_text_cache;
  st.fixed_text_cache_order <- [];
  st.current_page <- 1;
  let meta = {
    book with
    Plugin_intf.title = fd.fd_title;
    Plugin_intf.author = fd.fd_author;
    Plugin_intf.total_pages = n
  } in
  st.current_book_meta <- Some meta;
  (match st.ctx with
   | Some ctx -> ctx.Plugin_intf.current_book <- Some meta
   | None -> ());
  (match st.db with
   | Some db ->
       let last_page = Db.get_progress db book.id in
       if last_page > 1 then
         st.current_page <- min last_page (max 1 n)
   | None -> ());
  if fd.fd_page_text <> None then
    Printf.eprintf
      "[Reader] fixed document opened: pages=%d lazy_text=1 (total %.3fs)\n%!"
      n (Unix.gettimeofday () -. t0)
  else begin
    let text_pages = ref 0 and text_chars = ref 0 in
    Array.iter (fun (p : fixed_page_info) ->
      let len = String.length p.fp_text in
      if len > 0 then begin
        incr text_pages;
        text_chars := !text_chars + len
      end
    ) fd.fd_pages;
    Printf.eprintf
      "[Reader] fixed document opened: pages=%d text_pages=%d text_chars=%d (total %.3fs)\n%!"
      n !text_pages !text_chars (Unix.gettimeofday () -. t0)
  end

let on_book_open (book : book_handle) =
  let password =
    match st.pending_password with
    | Some p -> st.pending_password <- None; p
    | None -> ""
  in
  (* 先把当前书籍状态放入缓存，再切换；切回已缓存书籍时直接恢复，不重新解析/渲染 *)
  detach_current_state_for_open ();
  st.book_id <- book.id;
  st.current_page <- 1;
  let ext = String.lowercase_ascii (Filename.extension book.file_path) in
  st.current_format <-
    if String.length ext > 0 && ext.[0] = '.' then
      String.sub ext 1 (String.length ext - 1)
    else ext;
  match Hashtbl.find_opt book_cache book.id with
  | Some cs ->
      restore_cached_state book cs;
      trim_book_cache ()
  | None ->
      trim_book_cache ();
      let t0 = Unix.gettimeofday () in
      (match Book_format.parse_file_any ~password book.file_path with
       | Ok (Reflow_document doc) ->
           st.last_open_error <- "";
           open_reflow_document book doc t0
       | Ok (Fixed_document fd) ->
           st.last_open_error <- "";
           open_fixed_document book fd t0
       | Error msg ->
           st.last_open_error <- msg;
           st.doc <- None;
           st.fixed_doc <- None;
           st.pages <- [];
           st.chapter_pages <- [];
           st.cover_image_path <- None;
           st.cover_chapter_index <- None;
           st.cover_front_page <- false;
           Printf.eprintf "[Reader] failed to parse book: %s\n%!" msg)

let on_page_change (page : page_number) =
  st.current_page <- page;
  (match st.db with
   | Some db ->
       st.highlights <- Db.get_highlights_for_page db st.book_id page
   | _ -> ());
  (match st.db with
   | Some db -> Db.save_progress db st.book_id page
   | _ -> ())

let on_text_select (_text : string) (_start_off : int) (_end_off : int) = ()
let on_app_close () =
  (match st.db with
   | Some db -> Db.save_progress db st.book_id st.current_page
   | _ -> ())

(* ── 固定版式页面渲染 ── *)

let fixed_page_info_json (idx : int) : string =
  match st.fixed_doc with
  | None -> ""
  | Some fd ->
      let n = Array.length fd.fd_pages in
      if n = 0 then ""
      else
        let idx = max 0 (min (n - 1) idx) in
        let p = fd.fd_pages.(idx) in
        let esc s =
          let b = Buffer.create (String.length s) in
          String.iter (function
            | '"' -> Buffer.add_string b "\\\""
            | '\\' -> Buffer.add_string b "\\\\"
            | '\n' -> Buffer.add_string b "\\n"
            | '\r' -> Buffer.add_string b "\\r"
            | '\t' -> Buffer.add_string b "\\t"
            | c when Char.code c < 32 -> Buffer.add_char b ' '
            | c -> Buffer.add_char b c
          ) s;
          Buffer.contents b
        in
        Printf.sprintf
          {|{"page":%d,"width":%.2f,"height":%.2f,"label":"%s"}|}
          p.fp_index p.fp_width p.fp_height (esc p.fp_label)

let fixed_render_key ?theme (idx : int) (max_w : int) (max_h : int) : string =
  match theme with
  | None -> Printf.sprintf "%d_%d_%d" idx max_w max_h
  | Some ((br, bg, bb), (fr, fg, fb)) ->
      Printf.sprintf "%d_%d_%d_t%02x%02x%02x_%02x%02x%02x"
        idx max_w max_h br bg bb fr fg fb

(** 仅查询缓存中是否已有该页指定尺寸的渲染图片路径，不触发渲染 *)
let fixed_render_peek ?theme (page : int) (max_w : int) (max_h : int) : string =
  match st.fixed_doc with
  | None -> ""
  | Some fd ->
      let n = Array.length fd.fd_pages in
      if n = 0 then ""
      else begin
        let idx = max 0 (min (n - 1) (page - 1)) in
        let max_w = max 32 (min 8192 max_w) in
        let max_h = max 32 (min 8192 max_h) in
        let key = fixed_render_key ?theme idx max_w max_h in
        match Hashtbl.find_opt st.fixed_cache key with
        | Some path when Sys.file_exists path -> path
        | _ -> ""
      end

let fixed_render_path ?theme (page : int) (max_w : int) (max_h : int) : string =
  match st.fixed_doc with
  | None -> ""
  | Some fd ->
      let n = Array.length fd.fd_pages in
      if n = 0 then ""
      else begin
        let idx = max 0 (min (n - 1) (page - 1)) in
        let max_w = max 32 (min 8192 max_w) in
        let max_h = max 32 (min 8192 max_h) in
        let key = fixed_render_key ?theme idx max_w max_h in
        match Hashtbl.find_opt st.fixed_cache key with
        | Some path when Sys.file_exists path -> path
        | _ ->
            let t_render0 = Unix.gettimeofday () in
            let rendered =
              match theme, fd.fd_render_page_theme with
              | Some (theme_bg, theme_fg), Some render_theme ->
                  render_theme ~page:idx ~max_width:max_w ~max_height:max_h
                    ~theme_bg ~theme_fg
              | _ ->
                  fd.fd_render_page ~page:idx ~max_width:max_w ~max_height:max_h
            in
            Printf.eprintf "[Reader] fixed render page %d %dx%d: %.3fs
%!"
              (idx + 1) max_w max_h (Unix.gettimeofday () -. t_render0);
            (match rendered with
             | Error msg ->
                 Printf.eprintf "[Reader] fixed render page %d failed: %s\n%!"
                   (idx + 1) msg;
                 ""
             | Ok img ->
                 let dir =
                   match st.fixed_cache_dir with
                   | Some d -> d
                   | None ->
                       let d = Filename.concat (Filename.get_temp_dir_name ())
                           (Printf.sprintf "learningabook_fixed_%s_%d"
                              st.book_id (Unix.getpid ())) in
                       (try Unix.mkdir d 0o755 with _ -> ());
                       st.fixed_cache_dir <- Some d;
                       d
                 in
                 let ext =
                   if img.fi_ext = "" then ".png"
                   else if img.fi_ext.[0] = '.' then img.fi_ext
                   else "." ^ img.fi_ext
                 in
                 let path = Filename.concat dir (key ^ ext) in
                 (try
                    let oc = open_out_bin path in
                    output_string oc img.fi_data;
                    close_out oc;
                    Hashtbl.replace st.fixed_cache key path;
                    let order = key :: List.filter (fun k -> k <> key) st.fixed_cache_order in
                    let rec trim keys =
                      if List.length keys > fixed_cache_max then
                        match List.rev keys with
                        | oldest :: rest_rev ->
                            (match Hashtbl.find_opt st.fixed_cache oldest with
                             | Some old_path -> (try Sys.remove old_path with _ -> ())
                             | None -> ());
                            Hashtbl.remove st.fixed_cache oldest;
                            trim (List.rev rest_rev)
                        | [] -> []
                      else keys
                    in
                    st.fixed_cache_order <- trim order;
                    path
                  with _ -> ""))
      end

(* ── 固定版式文本选区：字符框布局按页惰性读取 ── *)

let get_fixed_layout (idx : int) : fixed_text_layout option =
  match st.fixed_doc with
  | None -> None
  | Some fd ->
      (match st.fixed_layout_cache with
       | Some (i, layout) when i = idx -> Some layout
       | _ ->
           (match fd.fd_page_layout with
            | None -> None
            | Some fn ->
                (match fn ~page:idx with
                 | Ok layout ->
                     st.fixed_layout_cache <- Some (idx, layout);
                     Some layout
                 | Error msg ->
                     Printf.eprintf "[Reader] fixed layout page %d failed: %s
%!"
                       (idx + 1) msg;
                     None)))

let clamp_page_index (page : int) : int =
  let n =
    match st.fixed_doc with
    | Some fd -> Array.length fd.fd_pages
    | None -> 0
  in
  if n = 0 then -1 else max 0 (min (n - 1) (page - 1))

let fixed_char_offset (page : int) (nx : float) (ny : float) : int =
  let idx = clamp_page_index page in
  if idx < 0 then 0
  else
    match get_fixed_layout idx with
    | None -> 0
    | Some layout ->
        let boxes = layout.ftl_boxes in
        if Array.length boxes = 0 then 0
        else begin
          let px = nx *. layout.ftl_width in
          let py = ny *. layout.ftl_height in
          let best = ref boxes.(0) in
          let best_d = ref max_float in
          Array.iter (fun (b : fixed_text_box) ->
            let x0 = b.ftb_x0 *. layout.ftl_width in
            let x1 = b.ftb_x1 *. layout.ftl_width in
            let y0 = b.ftb_y0 *. layout.ftl_height in
            let y1 = b.ftb_y1 *. layout.ftl_height in
            let dx =
              if px < x0 then x0 -. px
              else if px > x1 then px -. x1
              else 0.0
            in
            let dy =
              if py < y0 then y0 -. py
              else if py > y1 then py -. y1
              else 0.0
            in
            let d = dx *. dx +. dy *. dy in
            if d < !best_d then begin
              best_d := d;
              best := b
            end
          ) boxes;
          let b = !best in
          if nx < (b.ftb_x0 +. b.ftb_x1) /. 2.0 then b.ftb_start
          else b.ftb_end
        end

let fixed_range_rects (page : int) (sb : int) (eb : int) : string =
  let idx = clamp_page_index page in
  if idx < 0 || eb <= sb then ""
  else
    match get_fixed_layout idx with
    | None -> ""
    | Some layout ->
        let rects = ref [] in
        Array.iter (fun (b : fixed_text_box) ->
          if b.ftb_end > sb && b.ftb_start < eb then begin
            match !rects with
            | (x0, y0, x1, y1) :: rest
              when abs_float (y0 -. b.ftb_y0) < 0.006
                   && abs_float (y1 -. b.ftb_y1) < 0.006
                   && b.ftb_x0 <= x1 +. 0.015
                   && b.ftb_x0 >= x0 -. 0.015 ->
                rects := (x0, y0, max x1 b.ftb_x1, y1) :: rest
            | _ ->
                rects := (b.ftb_x0, b.ftb_y0, b.ftb_x1, b.ftb_y1) :: !rects
          end
        ) layout.ftl_boxes;
        List.rev !rects
        |> List.map (fun (x0, y0, x1, y1) ->
             Printf.sprintf "%.5f,%.5f,%.5f,%.5f" x0 y0 x1 y1)
        |> String.concat ";"

(** 提取归一化矩形区域内的文本层文字（按字符框中心落入选区筛选，
    同一行字符按间距补空格，换行处补 \n） *)
let fixed_region_text (page : int) (x0 : float) (y0 : float)
    (x1 : float) (y1 : float) : string =
  let idx = clamp_page_index page in
  if idx < 0 then ""
  else
    let rx0 = min x0 x1 and rx1 = max x0 x1 in
    let ry0 = min y0 y1 and ry1 = max y0 y1 in
    match get_fixed_layout idx with
    | None -> ""
    | Some layout ->
        let text = get_page_text (idx + 1) in
        let tlen = String.length text in
        let selected = ref [] in
        Array.iter (fun (b : fixed_text_box) ->
          let cx = (b.ftb_x0 +. b.ftb_x1) /. 2.0 in
          let cy = (b.ftb_y0 +. b.ftb_y1) /. 2.0 in
          if cx >= rx0 -. 0.001 && cx <= rx1 +. 0.001
             && cy >= ry0 -. 0.001 && cy <= ry1 +. 0.001 then
            selected := b :: !selected
        ) layout.ftl_boxes;
        let boxes = List.rev !selected in
        let buf = Buffer.create 64 in
        let prev : fixed_text_box option ref = ref None in
        List.iter (fun (b : fixed_text_box) ->
          (match !prev with
           | None -> ()
           | Some pb ->
               let cy b = (b.ftb_y0 +. b.ftb_y1) /. 2.0 in
               if abs_float (cy b -. cy pb) > 0.02 then
                 Buffer.add_char buf '\n'
               else if b.ftb_x0 -. pb.ftb_x1 > 0.008 then
                 Buffer.add_char buf ' ');
          let s = max 0 (min tlen b.ftb_start) in
          let e = max s (min tlen b.ftb_end) in
          if e > s then Buffer.add_substring buf text s (e - s);
          prev := Some b
        ) boxes;
        String.trim (Buffer.contents buf)

(* ── 固定版式页面链接（PDF 链接注释） ── *)

let fixed_page_links_json (page : int) : string =
  match st.fixed_doc with
  | None -> "[]"
  | Some fd ->
      (match fd.fd_page_links with
       | None -> "[]"
       | Some fn ->
           let idx = clamp_page_index page in
           if idx < 0 then "[]"
           else
             (match fn ~page:idx with
              | Error _ -> "[]"
              | Ok links ->
                  let json =
                    `List (List.map (fun (l : fixed_link) ->
                      let coords = [
                        ("x0", `Float l.fl_x0);
                        ("y0", `Float l.fl_y0);
                        ("x1", `Float l.fl_x1);
                        ("y1", `Float l.fl_y1);
                      ] in
                      match l.fl_kind with
                      | Fl_goto p ->
                          `Assoc (("kind", `String "goto")
                                  :: ("page", `Int p) :: coords)
                      | Fl_uri u ->
                          `Assoc (("kind", `String "uri")
                                  :: ("url", `String u) :: coords)
                    ) links)
                  in
                  try Yojson.Basic.to_string json with _ -> "[]"))

(* ── UI ── *)

let sidebar_colors (theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ]) =
  match theme with
  | `Light -> ((240, 240, 240), (40, 40, 40), (70, 130, 190))
  | `Dark -> ((38, 38, 38), (225, 225, 225), (138, 190, 240))
  | `Paper -> ((243, 232, 208), (80, 60, 40), (150, 90, 40))
  | `Ocean | `Forest | `Custom -> ((40, 54, 72), (228, 234, 242), (130, 180, 240))

let utf8_truncate (s : string) (max_chars : int) : string =
  let n = String.length s in
  let pos = ref 0 and count = ref 0 in
  while !pos < n && !count < max_chars do
    let c = Char.code s.[!pos] in
    let len =
      if c < 0x80 then 1
      else if c land 0xE0 = 0xC0 then 2
      else if c land 0xF0 = 0xE0 then 3
      else 4
    in
    pos := min n (!pos + len);
    incr count
  done;
  if !pos >= n then s else String.sub s 0 !pos ^ "..."

let sidebar_widget (ctx : context) : Bogue.Layout.t option =
  let open Bogue in
  match ctx.current_book with
  | None -> None
  | Some book ->
      let (_, fg, accent) = sidebar_colors ctx.theme in
      let w = 170 in
      let title_text =
        let t = String.trim book.title in
        if t <> "" then t
        else
          let b = Filename.basename book.file_path in
          if b <> "" then b else "—"
      in
      let total = try page_count () with _ -> 0 in
      let fmt =
        if st.current_format = "" then "?"
        else String.uppercase_ascii st.current_format
      in
      let rooms = [
        Layout.resident ~w ~h:20
          (Widget.label ~size:12 ~align:Draw.Min ~fg:(Draw.opaque accent)
             (utf8_truncate title_text 24));
        Layout.resident ~w ~h:20
          (Widget.label ~size:11 ~align:Draw.Min ~fg:(Draw.opaque fg)
             (Printf.sprintf "%s  %d / %d" fmt (max 1 ctx.current_page)
                (max 1 total)));
      ] in
      let selection_line =
        match ctx.selection_range, ctx.selected_text with
        | Some (s, e), Some txt when e > s ->
            [ Layout.resident ~w ~h:18
                (Widget.label ~size:11 ~align:Draw.Min
                   ~fg:(Draw.opaque fg)
                   (Plugin_ui_hooks.tr "plugin.reading_progress.selection"
                    ^ ": "
                    ^ string_of_int (String.length (String.trim txt)))) ]
        | _ -> []
      in
      Some
        (Layout.tower ~name:"reader_plugin_sidebar" ~sep:4 ~hmargin:0
           ~vmargin:2 ~align:Draw.Min (rooms @ selection_line))

(* 内置 GUI 已提供书签、选区高亮、导出等入口；这里不再重复贡献菜单项与工具栏按钮，
   仅保留“插件”页签中的 sidebar_widget，避免与原生菜单/工具栏重复。 *)
let toolbar_buttons () : (string * (unit -> unit)) list = []

let menu_items () : (string * (unit -> unit)) list = []

(* ── Data ── *)

let handle_request (req : string) : string option =
  match String.split_on_char ':' req with
  | ["get_current_page"] -> Some (string_of_int st.current_page)
  | ["get_page_count"] -> Some (string_of_int (page_count ()))
  | ["get_document_kind"] ->
      Some (match st.fixed_doc with Some _ -> "fixed" | None -> "text")
  | ["get_document_format"] ->
      Some st.current_format
  | ["get_cover_image"] ->
      Some (match st.cover_image_path with Some p -> p | None -> "")
  | ["get_cover_chapter"] ->
      Some (match st.cover_chapter_index with
            | Some i -> string_of_int i
            | None -> "")
  | ["get_cover_front"] ->
      Some (if st.cover_front_page then "1" else "0")
  | ["get_fixed_page_count"] ->
      Some (match st.fixed_doc with
            | Some fd -> string_of_int (Array.length fd.fd_pages)
            | None -> "0")
  | ["get_fixed_page_sizes"] ->
      (match st.fixed_doc with
       | Some fd ->
           Array.to_list fd.fd_pages
           |> List.map (fun p ->
                Printf.sprintf "%.2f,%.2f" p.fp_width p.fp_height)
           |> String.concat ";"
           |> fun s -> Some s
       | None -> Some "")
  | ["get_fixed_page_info"; page_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:1 in
      Some (fixed_page_info_json (max 0 (page - 1)))
  | ["get_fixed_page_text"; page_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      Some (get_page_text page)
  | ["get_fixed_page_render"; page_str; max_w_str; max_h_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      let max_w = int_of_string_opt max_w_str |> Option.value ~default:800 in
      let max_h = int_of_string_opt max_h_str |> Option.value ~default:1200 in
      Some (fixed_render_path page max_w max_h)
  | ["get_fixed_page_render_theme"; page_str; max_w_str; max_h_str;
     br_str; bg_str; bb_str; fr_str; fg_str; fb_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      let max_w = int_of_string_opt max_w_str |> Option.value ~default:800 in
      let max_h = int_of_string_opt max_h_str |> Option.value ~default:1200 in
      let byte s =
        match int_of_string_opt s with
        | Some v -> max 0 (min 255 v)
        | None -> 0
      in
      let theme =
        ((byte br_str, byte bg_str, byte bb_str),
         (byte fr_str, byte fg_str, byte fb_str))
      in
      Some (fixed_render_path ~theme page max_w max_h)
  | ["peek_fixed_page_render"; page_str; max_w_str; max_h_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      let max_w = int_of_string_opt max_w_str |> Option.value ~default:800 in
      let max_h = int_of_string_opt max_h_str |> Option.value ~default:1200 in
      Some (fixed_render_peek page max_w max_h)
  | ["peek_fixed_page_render_theme"; page_str; max_w_str; max_h_str;
     br_str; bg_str; bb_str; fr_str; fg_str; fb_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      let max_w = int_of_string_opt max_w_str |> Option.value ~default:800 in
      let max_h = int_of_string_opt max_h_str |> Option.value ~default:1200 in
      let byte s =
        match int_of_string_opt s with
        | Some v -> max 0 (min 255 v)
        | None -> 0
      in
      let theme =
        ((byte br_str, byte bg_str, byte bb_str),
         (byte fr_str, byte fg_str, byte fb_str))
      in
      Some (fixed_render_peek ~theme page max_w max_h)
  | ["get_fixed_char_offset"; page_str; nx_str; ny_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      let nx = float_of_string_opt nx_str |> Option.value ~default:0.0 in
      let ny = float_of_string_opt ny_str |> Option.value ~default:0.0 in
      Some (string_of_int (fixed_char_offset page nx ny))
  | ["get_fixed_range_rects"; page_str; start_str; end_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      let s = int_of_string_opt start_str |> Option.value ~default:0 in
      let e = int_of_string_opt end_str |> Option.value ~default:0 in
      Some (fixed_range_rects page s e)
  | ["get_fixed_region_text"; page_str; x0_str; y0_str; x1_str; y1_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      let f s = float_of_string_opt s |> Option.value ~default:0.0 in
      Some (fixed_region_text page (f x0_str) (f y0_str) (f x1_str) (f y1_str))
  | ["get_fixed_page_links"; page_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      Some (fixed_page_links_json page)
  | ["get_page_content"; page_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      Some (get_page_text page)
  | ["get_chapter_texts"] ->
      (match st.fixed_doc with
       | Some fd ->
           let texts =
             Array.to_list fd.fd_pages
             |> List.map (fun p -> get_fixed_page_text_lazy p.fp_index)
           in
           Some (String.concat "\x00" texts)
       | None ->
           (match st.doc with
            | None -> Some ""
            | Some doc ->
                let t0 = Unix.gettimeofday () in
                let texts = List.map (fun ch ->
                  String.concat "\n\n" (List.map (fun p -> p.p_text) ch.c_paragraphs)
                ) doc.chapters in
                let result = String.concat "\x00" texts in
                let t1 = Unix.gettimeofday () in
                Printf.eprintf "[Reader] get_chapter_texts raw: %.3fs (len=%d, ch=%d)\n%!"
                  (t1 -. t0) (String.length result) (List.length texts);
                Some result))
  | ["get_all_text"] ->
      (match st.fixed_doc with
       | Some fd ->
           let parts =
             Array.to_list fd.fd_pages
             |> List.map (fun p -> get_fixed_page_text_lazy p.fp_index)
           in
           Some (String.concat "\n\n" parts)
       | None ->
           (match st.doc with
            | None -> Some ""
            | Some doc ->
                let parts = List.map (fun ch ->
                  let paras = List.map (fun p -> p.p_text) ch.c_paragraphs in
                  paras
                ) doc.chapters in
                Some (String.concat "\n\n" (List.concat parts))))
  | ["get_toc"] ->
      let toc = List.map (fun (title, page, depth) ->
        Printf.sprintf {|{"title":"%s","page":%d,"depth":%d}|}
          (String.concat "\\\"" (String.split_on_char '"' title))
          page depth
      ) st.chapter_pages in
      Some ("[" ^ String.concat "," toc ^ "]")
  | ["set_open_password"; hex_pw] ->
      let pw = hex_decode hex_pw in
      st.pending_password <- if pw = "" then None else Some pw;
      Some "ok"
  | ["clear_open_password"] ->
      st.pending_password <- None;
      Some "ok"
  | ["get_last_open_error"] ->
      Some st.last_open_error
  | ["probe_open"; hex_pw; hex_path] ->
      let pw = hex_decode hex_pw in
      let path = hex_decode hex_path in
      (match Book_format.probe_file_any ~password:pw path with
       | Ok () -> Some "ok"
       | Error msg ->
           if contains_sub msg "PDF_PASSWORD_REQUIRED" then Some "password"
           else Some "ok")
  | _ -> None
