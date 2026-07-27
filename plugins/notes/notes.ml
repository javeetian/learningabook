open Plugin_intf

type state = {
  mutable db : Db.t option;
  mutable notes : Db.note list;
  mutable book_id : string;
  mutable current_page : int;
}

let st = {
  db = None;
  notes = [];
  book_id = "";
  current_page = 1;
}

(** 注入数据库句柄 —— 由 main.ml 在注册前调用 *)
let set_db (db : Db.t) =
  st.db <- Some db

let name = "Notes"
let version = "0.1.0"
let description = "Paragraph annotations and highlight notes plugin"

(* ── 生命周期 ── *)

let on_load (_ctx : context) = ()

let on_unload () =
  st.notes <- []

let on_book_open (book : book_handle) =
  st.book_id <- book.id

let on_page_change (page : page_number) =
  st.current_page <- page;
  (match st.db with
   | Some db ->
       st.notes <- Db.get_notes_for_page db st.book_id page
   | None -> ())

let on_text_select (_text : string) (_start_off : int) (_end_off : int) =
  ()

let on_app_close () = ()

(* ── UI ── *)

let sidebar_widget (_ctx : context) : Bogue.Layout.t option =
  (* TODO: 阶段二用 Bogue 渲染笔记列表
     if st.notes = [] then None
     else
       let items = List.map (fun note ->
         let text = Bogue.Widget.rich_text note.n_content in
         let card = Bogue.Widget.frame ~style:`Raised text in
         card
       ) st.notes in
       Some (Bogue.Layout.flat ~name:"notes_list" items) *)
  None

let toolbar_buttons () : (string * (unit -> unit)) list =
  [
    ("Add Note", fun () ->
       match st.db with
       | Some db ->
           (* TODO: 弹出批注输入框，保存到 DB *)
           ignore (Db.add_note db st.book_id st.current_page None "");
           st.notes <- Db.get_notes_for_page db st.book_id st.current_page
       | None -> ());
  ]

let menu_items () : (string * (unit -> unit)) list =
  [
    ("Export Notes (Markdown)", fun () ->
       ());
    ("Export Notes (PDF)", fun () ->
       ());
  ]

(* ── 数据导出 ── *)

let handle_request (req : string) : string option =
  match String.split_on_char ':' req with
  | ["get_highlights"; page_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      (match st.db with
       | Some db ->
           let highlights = Db.get_highlights_for_page db st.book_id page in
           let json_items = List.map (fun h ->
             Printf.sprintf {|{"id":%d,"text":"%s","color":"%s"}|}
               h.Db.h_id h.Db.h_text h.Db.h_color
           ) highlights in
           Some ("[" ^ String.concat "," json_items ^ "]")
       | None -> None)
  | ["get_notes"; page_str] ->
      let page = int_of_string_opt page_str |> Option.value ~default:st.current_page in
      (match st.db with
       | Some db ->
           let notes = Db.get_notes_for_page db st.book_id page in
           let json_items = List.map (fun n ->
             Printf.sprintf {|{"id":%d,"content":"%s"}|}
               n.Db.n_id n.Db.n_content
           ) notes in
           Some ("[" ^ String.concat "," json_items ^ "]")
       | None -> None)
  | _ -> None
