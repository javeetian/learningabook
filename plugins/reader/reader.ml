open Plugin_intf
open Epub_parser
open Paginator

(** 插件内部状态 *)
type state = {
  mutable db : Db.t option;
  mutable epub : epub_data option;
  mutable pages : page list;
  mutable highlights : Db.highlight list;
  mutable current_color : string;
  mutable book_id : string;
  mutable current_page : int;
  mutable ctx : context option;
}

let st = {
  db = None;
  epub = None;
  pages = [];
  highlights = [];
  current_color = "#FFFF00";
  book_id = "";
  current_page = 1;
  ctx = None;
}

(** 注入数据库句柄 —— 由 main.ml 在注册前调用 *)
let set_db (db : Db.t) =
  st.db <- Some db

let name = "Reader"
let version = "0.1.0"
let description = "EPUB ebook reader core plugin"

(** ── 生命周期钩子 ── *)

let on_load (ctx : context) =
  st.ctx <- Some ctx

let on_unload () =
  st.epub <- None;
  st.pages <- [];
  st.highlights <- [];
  st.ctx <- None

let on_book_open (book : book_handle) =
  st.book_id <- book.id;
  (match Epub_parser.parse book.file_path with
   | Ok epub ->
       st.epub <- Some epub;
       let all_paragraphs = List.concat_map (fun ch ->
         ch.c_paragraphs
       ) epub.chapters in
       let first_chapter_title =
         match epub.chapters with
         | [] -> ""
         | ch :: _ -> ch.c_title
       in
       st.pages <- Paginator.paginate
         ~paragraphs:all_paragraphs
         ~chapter_title:first_chapter_title
         ~line_height:20
         ~lines_per_page:40;
       (* 更新 context 中的 book_handle *)
       (match st.ctx with
        | Some ctx ->
            let total_pages = List.length st.pages in
            ctx.Plugin_intf.current_book <- Some {
              book with
              Plugin_intf.title = epub.Epub_parser.title;
              Plugin_intf.author = epub.Epub_parser.author;
              Plugin_intf.total_pages = total_pages;
            }
        | None -> ());
       (match st.db with
        | Some db ->
            let last_page = Db.get_progress db book.id in
            if last_page > 1 then
              st.current_page <- last_page
        | None -> ())
   | Error msg ->
       Printf.eprintf "[Reader] failed to parse EPUB: %s\n%!" msg)

let on_page_change (page : page_number) =
  st.current_page <- page;
  (match st.db with
   | Some db ->
       st.highlights <- Db.get_highlights_for_page db st.book_id page
   | _ -> ());
  (match st.db with
   | Some db ->
       Db.save_progress db st.book_id page
   | _ -> ())

let on_text_select (_text : string) (_start_off : int) (_end_off : int) =
  ()

let on_app_close () =
  (match st.db with
   | Some db ->
       Db.save_progress db st.book_id st.current_page
   | _ -> ())

(** ── UI 贡献点 ── *)

let sidebar_widget (_ctx : context) : Bogue.Layout.t option =
  (* TODO: 阶段二实现目录树 widget
     match st.epub with
     | None -> None
     | Some epub ->
         遍历 epub.chapters，为每章创建可点击标签，跳转到对应页码 *)
  None

let toolbar_buttons () : (string * (unit -> unit)) list =
  [
    ("Bookmark", fun () ->
       match st.db with
       | Some db -> Db.add_bookmark db st.book_id st.current_page ""
       | None -> ());
    ("Highlight", fun () ->
       match st.db with
       | Some db ->
           (* TODO: 从 context 读取 selected_text 和 selection_range *)
           ignore (Db.add_highlight db st.book_id st.current_page 0 0 "" st.current_color)
       | None -> ());
  ]

let menu_items () : (string * (unit -> unit)) list =
  [
    ("Open...", fun () ->
       ());
    ("Export Notes...", fun () ->
       ());
  ]

(** ── 数据导出 ── *)

let handle_request (req : string) : string option =
  match String.split_on_char ':' req with
  | ["get_current_page"] ->
      (match st.epub with
       | Some _ -> Some (string_of_int st.current_page)
       | None -> None)
  | ["get_page_count"] ->
      Some (string_of_int (List.length st.pages))
  | ["get_page_content"; page_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      (try
         let p = List.find (fun p -> p.Paginator.page_num = page) st.pages in
         let text = String.concat "\n\n"
             (List.map (fun para -> para.Epub_parser.p_text) p.Paginator.paragraphs) in
         Some text
       with Not_found -> Some "(empty page)")
  | ["get_toc"] ->
      (match st.epub with
       | Some epub ->
           let toc = List.map (fun ch ->
             Printf.sprintf {|{"title":"%s"}|} ch.c_title
           ) epub.chapters in
           Some ("[" ^ String.concat "," toc ^ "]")
       | None -> None)
  | _ -> None
