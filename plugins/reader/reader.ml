open Plugin_intf
open Book_format

type state = {
  mutable db : Db.t option;
  mutable doc : document option;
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
}

let st = {
  db = None;
  doc = None;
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
}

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

let get_page_text page_num =
  match List.nth_opt st.pages (page_num - 1) with
  | Some t -> t
  | None -> "(empty page)"

let set_db (db : Db.t) = st.db <- Some db

let name = "Reader"
let version = "0.1.0"
let description = "Book reader core plugin (format-agnostic)"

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
  st.doc <- None;
  st.highlights <- [];
  st.ctx <- None

let write_cover_image (book_id : string) (cover : (string * string) option) =
  match cover with
  | None -> None
  | Some (ext, data) ->
      (try
         let path =
           Filename.concat (Filename.get_temp_dir_name ())
             ("learningabook_cover_" ^ book_id ^ ext)
         in
         let oc = open_out_bin path in
         output_string oc data;
         close_out oc;
         Some path
       with _ -> None)

let on_book_open (book : book_handle) =
  st.book_id <- book.id;
  st.current_page <- 1;
  remove_cover_temp_file ();
  let t0 = Unix.gettimeofday () in
  (match Book_format.parse_file book.file_path with
   | Ok doc ->
       let t1 = Unix.gettimeofday () in
       Printf.eprintf "[Reader] Book_format.parse_file: %.3fs\n%!" (t1 -. t0);
       st.doc <- Some doc;
       st.cover_image_path <- write_cover_image book.id doc.Book_format.cover_image;
       let rec find_cover i = function
         | [] -> None
         | ch :: rest ->
             if ch.c_is_cover then Some i else find_cover (i + 1) rest
       in
       st.cover_chapter_index <-
         (match st.cover_image_path with
          | Some _ -> find_cover 0 doc.Book_format.chapters
          | None -> None);
       (* 封面图片存在但没有对应的独立封面章节（例如封面 XHTML 在目录首个章节之前
          被跳过，或只有 OPF cover 元数据）时，把它作为第一章前的一页显示 *)
       st.cover_front_page <-
         (st.cover_image_path <> None
          && st.cover_chapter_index = None
          && doc.Book_format.chapters <> []);
       repaginate ();
       let t2 = Unix.gettimeofday () in
       Printf.eprintf "[Reader] repaginate: %.3fs (total %.3fs)\n%!" (t2 -. t1) (t2 -. t0);
       (match st.ctx with
        | Some ctx ->
            ctx.Plugin_intf.current_book <- Some {
              book with
              Plugin_intf.title = doc.Book_format.title;
              Plugin_intf.author = doc.Book_format.author;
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
  | ["get_cover_image"] ->
      Some (match st.cover_image_path with Some p -> p | None -> "")
  | ["get_cover_chapter"] ->
      Some (match st.cover_chapter_index with
            | Some i -> string_of_int i
            | None -> "")
  | ["get_cover_front"] ->
      Some (if st.cover_front_page then "1" else "0")
  | ["get_page_content"; page_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      Some (get_page_text page)
  | ["get_chapter_texts"] ->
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
           Some result)
  | ["get_all_text"] ->
      (match st.doc with
       | None -> Some ""
       | Some doc ->
           let parts = List.map (fun ch ->
             let paras = List.map (fun p -> p.p_text) ch.c_paragraphs in
             paras
           ) doc.chapters in
           Some (String.concat "\n\n" (List.concat parts)))
  | ["get_toc"] ->
      let toc = List.map (fun (title, page, depth) ->
        Printf.sprintf {|{"title":"%s","page":%d,"depth":%d}|}
          (String.concat "\\\"" (String.split_on_char '"' title))
          page depth
      ) st.chapter_pages in
      Some ("[" ^ String.concat "," toc ^ "]")
  | _ -> None
