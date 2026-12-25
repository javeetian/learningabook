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
  let book_id =
    match ctx.current_book with
    | Some b -> b.id
    | None -> st.book_id
  in
  if book_id = "" then None
  else begin
    let notes =
      match st.db with
      | Some db ->
          (try Db.get_notes_for_book db book_id with _ -> [])
          |> List.filter (fun (n : Db.note) -> String.trim n.Db.n_content <> "")
      | None -> []
    in
    let notes =
      if notes <> [] then notes
      else
        st.notes
        |> List.filter (fun (n : Db.note) -> String.trim n.Db.n_content <> "")
    in
    if notes = [] then None
    else begin
      let (_, fg, accent) = sidebar_colors ctx.theme in
      let w = 170 in
      let title_text =
        let n = List.length notes in
        try
          Printf.sprintf
            (Scanf.format_from_string (Plugin_ui_hooks.tr "notes.count") "%d") n
        with _ -> string_of_int n
      in
      let title =
        Layout.resident ~w ~h:20
          (Widget.label ~size:12 ~align:Draw.Min ~fg:(Draw.opaque accent)
             title_text)
      in
      let rows =
        notes
        |> List.filteri (fun i _ -> i < 8)
        |> List.map (fun (n : Db.note) ->
             let text = utf8_truncate (String.trim n.Db.n_content) 22 in
             Layout.resident ~w ~h:20
               (Widget.label ~size:12 ~align:Draw.Min
                  ~fg:(Draw.opaque fg) text))
      in
      let extra =
        let rest = List.length notes - 8 in
        if rest > 0 then
          [ Layout.resident ~w ~h:18
              (Widget.label ~size:11 ~align:Draw.Min
                 ~fg:(Draw.opaque fg) (Printf.sprintf "+%d" rest)) ]
        else []
      in
      Some
        (Layout.tower ~name:"notes_plugin_sidebar" ~sep:4 ~hmargin:0
           ~vmargin:2 ~align:Draw.Min (title :: rows @ extra))
    end
  end

(* 内置 GUI 已提供完整的笔记/导出/打印入口；这里不再重复贡献菜单项与工具栏按钮，
   仅保留“插件”页签中的 sidebar_widget，避免与文件菜单/原生工具栏重复。 *)
let toolbar_buttons () : (string * (unit -> unit)) list = []

let menu_items () : (string * (unit -> unit)) list = []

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
