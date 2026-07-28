open Plugin_intf
open Epub_parser

type state = {
  mutable db : Db.t option;
  mutable epub : epub_data option;
  mutable highlights : Db.highlight list;
  mutable current_color : string;
  mutable book_id : string;
  mutable current_page : int;
  mutable ctx : context option;
  mutable pages : string list;  (* 简单分页：每页一段文本 *)
}

let st = {
  db = None;
  epub = None;
  highlights = [];
  current_color = "#FFFF00";
  book_id = "";
  current_page = 1;
  ctx = None;
  pages = [];
}

(** 简单分页：每 ~50 段或 ~3000 字符切一页 *)
let repaginate () =
  match st.epub with
  | None -> st.pages <- []
  | Some epub ->
      let all_paras = List.concat_map (fun ch -> ch.c_paragraphs) epub.chapters in
      let pages = ref [] in
      let buf = ref [] in
      let chars = ref 0 in
      let push () =
        if !buf <> [] then
          pages := String.concat "\n\n" (List.rev !buf) :: !pages;
        buf := [];
        chars := 0
      in
      List.iter (fun p ->
        let text = p.p_text in
        let len = String.length text in
        if !chars + len > 8000 && !buf <> [] then push ();
        buf := text :: !buf;
        chars := !chars + len;
        (* 每 ~100 段也切一下 *)
        if List.length !buf >= 100 then push ()
      ) all_paras;
      push ();
      st.pages <- List.rev !pages;
      (match st.ctx with
       | Some ctx ->
           (match ctx.Plugin_intf.current_book with
            | Some book ->
                ctx.Plugin_intf.current_book <- Some
                  { book with Plugin_intf.total_pages = List.length !pages }
            | None -> ())
       | None -> ());
      st.current_page <- min st.current_page (max 1 (List.length !pages))

let get_page_text page_num =
  match List.nth_opt st.pages (page_num - 1) with
  | Some t -> t
  | None -> "(empty page)"

let set_db (db : Db.t) = st.db <- Some db

let name = "Reader"
let version = "0.1.0"
let description = "EPUB ebook reader core plugin"

(* ── Lifecycle ── *)

let on_load (ctx : context) = st.ctx <- Some ctx

let on_unload () =
  st.epub <- None;
  st.highlights <- [];
  st.ctx <- None

let on_book_open (book : book_handle) =
  st.book_id <- book.id;
  st.current_page <- 1;
  (match Epub_parser.parse book.file_path with
   | Ok epub ->
       st.epub <- Some epub;
       repaginate ();
       (match st.ctx with
        | Some ctx ->
            ctx.Plugin_intf.current_book <- Some {
              book with
              Plugin_intf.title = epub.Epub_parser.title;
              Plugin_intf.author = epub.Epub_parser.author;
              Plugin_intf.total_pages = 1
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
   | Some db -> Db.save_progress db st.book_id page
   | _ -> ())

let on_text_select (_text : string) (_start_off : int) (_end_off : int) = ()
let on_app_close () =
  (match st.db with
   | Some db -> Db.save_progress db st.book_id st.current_page
   | _ -> ())

(* ── UI ── *)

let sidebar_widget (_ctx : context) : Bogue.Layout.t option = None

let toolbar_buttons () : (string * (unit -> unit)) list =
  [ ("Bookmark", fun () ->
       match st.db with
       | Some db -> Db.add_bookmark db st.book_id st.current_page ""
       | None -> ());
    ("Highlight", fun () ->
       match st.db with
       | Some db ->
           ignore (Db.add_highlight db st.book_id st.current_page 0 0 "" st.current_color)
       | None -> ()); ]

let menu_items () : (string * (unit -> unit)) list =
  [ ("Open...", fun () -> ());
    ("Export Notes...", fun () -> ()); ]

(* ── Data ── *)

let handle_request (req : string) : string option =
  match String.split_on_char ':' req with
  | ["get_current_page"] -> Some (string_of_int st.current_page)
  | ["get_page_count"] -> Some (string_of_int (List.length st.pages))
  | ["get_page_content"; page_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      Some (get_page_text page)
  | ["get_all_text"] ->
      (match st.epub with
       | None -> Some ""
       | Some epub ->
           let all = List.concat_map (fun ch ->
             List.map (fun p -> p.p_text) ch.c_paragraphs
           ) epub.chapters in
           Some (String.concat "\n\n" all))
  | ["get_toc"] ->
      (match st.epub with
       | Some epub ->
           let toc = List.map (fun ch ->
             Printf.sprintf {|{"title":"%s"}|} ch.c_title
           ) epub.chapters in
           Some ("[" ^ String.concat "," toc ^ "]")
       | None -> None)
  | _ -> None
