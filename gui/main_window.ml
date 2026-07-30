open Styles

type layout_mode = Reading | NoteTaking | Classroom

type window_state = {
  mutable mode : layout_mode;
  mutable left_visible : bool;
  mutable right_visible : bool;
  mutable left_width : int;
  mutable right_width : int;
}

(* ── Engine state ── *)
let engine_font : Engine.font option ref = ref None
let engine_canvas : Engine.canvas option ref = ref None
let engine_pages : Engine.page list ref = ref []
let engine_cur_page : int ref = ref 0
let kernel_ref : Kernel.t option ref = ref None
let db_ref : Db.t option ref = ref None
let statusbar_room : Bogue.Layout.t option ref = ref None
let reader_room : Bogue.Layout.t option ref = ref None

(** 获取全书文本 *)
let get_book_text (kernel : Kernel.t) : string =
  let ctx = Kernel.get_ctx kernel in
  match ctx.Plugin_intf.current_book with
  | None -> "Welcome to Learning A Book\n\nOpen an EPUB file via File -> Open..."
  | Some _ ->
      match Kernel.request kernel "Reader" "get_all_text" with
      | Some text when text <> "" -> text
      | _ -> "(loading...)"

(** 排版全书 *)
let do_full_layout () =
  match !engine_font, !engine_canvas with
  | Some font, Some canvas ->
      let text = match !kernel_ref with Some k -> get_book_text k | None -> "" in
      let max_w = max 100 (canvas.Engine.width - 20) in
      let lines = Engine.layout_text font ~max_width:max_w text in
      engine_pages := Engine.paginate ~lines ~viewport_height:canvas.Engine.height;
      engine_cur_page := 0
  | _ -> ()

(** 渲染当前页 *)
let render_cur () =
  match !engine_font, !engine_canvas with
  | Some font, Some canvas ->
      let color = Tsdl.Sdl.Color.create ~r:30 ~g:30 ~b:30 ~a:255 in
      (match List.nth_opt !engine_pages !engine_cur_page with
       | Some page -> Engine.render_page canvas font page color
       | None -> ())
  | _ -> ()

let refresh_statusbar () =
  let open Bogue in
  match !kernel_ref, !statusbar_room with
  | Some kernel, Some room ->
      let ctx = Kernel.get_ctx kernel in
      let total = List.length !engine_pages in
      let cur = if total = 0 then 0 else !engine_cur_page + 1 in
      let info = match ctx.Plugin_intf.current_book with
        | Some book ->
            Printf.sprintf "Page %d / %d   %s — %s"
              cur total book.Plugin_intf.title book.Plugin_intf.author
        | None -> "No book opened" in
      Widget.set_text (Layout.widget room) info;
      Widget.update (Layout.widget room)
  | _ -> ()

let go_page delta =
  let total = List.length !engine_pages in
  if total = 0 then () else
  let new_page = !engine_cur_page + delta in
  if new_page >= 0 && new_page < total then begin
    engine_cur_page := new_page;
    render_cur ();
    refresh_statusbar ();
    (match !kernel_ref with
     | Some kernel -> Kernel.go_to_page kernel (new_page + 1)
     | None -> ())
  end

(* ── 菜单栏 ── *)
let build_menubar (kernel : Kernel.t) : Bogue.Layout.t =
  let open Bogue in
  let file_menu : Menu.entry list = [
    { Menu.label = Menu.Text "Open...";
      Menu.content = Menu.Action (fun () ->
        let home = try Sys.getenv "HOME" with Not_found -> "/" in
        File.select_file home (fun path ->
          let book : Plugin_intf.book_handle = {
            Plugin_intf.id = Digest.to_hex (Digest.string path);
            Plugin_intf.title = Filename.basename path;
            Plugin_intf.author = "Unknown";
            Plugin_intf.file_path = path;
            Plugin_intf.total_pages = 1;
          } in
          Kernel.open_book kernel book;
          (match !db_ref with Some d -> Db.save_setting d "last_file" path | None -> ());
          do_full_layout ();
          render_cur ();
          refresh_statusbar ())) };
    { Menu.label = Menu.Text "Close";
      Menu.content = Menu.Action (fun () -> Kernel.shutdown kernel; exit 0) };
  ] in
  let entries : Menu.entry list = [
    { Menu.label = Menu.Text "File"; Menu.content = Menu.Flat file_menu };
  ] in
  Menu.bar entries

(* ── 工具栏 ── *)
let build_toolbar (kernel : Kernel.t) : Bogue.Layout.t =
  let open Bogue in
  let prev_btn = Widget.button ~kind:Button.Trigger "< Prev"
      ~action:(fun _ -> go_page (-1)) in
  let next_btn = Widget.button ~kind:Button.Trigger "Next >"
      ~action:(fun _ -> go_page 1) in
  let reflow_btn = Widget.button ~kind:Button.Trigger "Reflow"
      ~action:(fun _ -> do_full_layout (); render_cur ()) in
  let theme_btn = Widget.button ~kind:Button.Switch "Dark"
      ~action:(fun _ -> Kernel.toggle_theme kernel) in
  Layout.flat_of_w ~name:"toolbar" ~sep:4 ~h:toolbar_height
    [prev_btn; next_btn; reflow_btn; theme_btn]

(* ── 状态栏 ── *)
let build_statusbar (_kernel : Kernel.t) : Bogue.Layout.t =
  let open Bogue in
  let room = Layout.resident ~h:statusbar_height (Widget.label "No book opened") in
  statusbar_room := Some room;
  room

(* ── 主体 ── *)
let build_body (_kernel : Kernel.t) (state : window_state) : Bogue.Layout.t =
  let open Bogue in
  let left_panel =
    if not state.left_visible then None
    else Some (Layout.resident ~name:"left_sidebar" ~w:150 ~h:560 (Widget.label "TOC"))
  in
  let canvas = Engine.create_canvas ~width:800 ~height:560 () in
  engine_canvas := Some canvas;
  let room = Layout.resident ~name:"reader_area" (Engine.widget canvas) in
  reader_room := Some room;
  let right_panel =
    if not state.right_visible then None
    else Some (Layout.resident ~name:"right_sidebar" ~w:200 ~h:560 (Widget.label "Notes"))
  in
  let rooms = List.filter_map (fun x -> x) [left_panel; Some room; right_panel] in
  Layout.flat ~name:"main_body" ~sep:2 rooms

let build_layout (kernel : Kernel.t) (state : window_state) : Bogue.Layout.t =
  let open Bogue in
  let layout = Layout.tower ~name:"root" ~sep:0 ~margins:0 [
    build_menubar kernel;
    build_toolbar kernel;
    build_body kernel state;
    build_statusbar kernel;
  ] in
  Layout.set_size ~keep_resize:true layout ~w:1200 ~h:650;
  layout

let run_app (kernel : Kernel.t) (db : Db.t) : unit =
  let open Bogue in
  kernel_ref := Some kernel;
  db_ref := Some db;
  engine_font := Some (Engine.open_font ~size:18 Engine.default_font_path);
  let state = {
    mode = Reading;
    left_visible = true;
    right_visible = true;
    left_width = 150;
    right_width = 200;
  } in
  let layout = build_layout kernel state in
  let shortcuts = Main.shortcuts_empty () in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.pageup (fun _ -> go_page (-1)) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.pagedown (fun _ -> go_page 1) in
  let board = Main.of_layout ~shortcuts layout in
  (* 自动打开上次文件 *)
  (match Db.load_setting db "last_file" with
   | Some path when Sys.file_exists path ->
       let book : Plugin_intf.book_handle = {
         Plugin_intf.id = Digest.to_hex (Digest.string path);
         Plugin_intf.title = Filename.basename path;
         Plugin_intf.author = "Unknown";
         Plugin_intf.file_path = path;
         Plugin_intf.total_pages = 1;
       } in
       Kernel.open_book kernel book;
       do_full_layout ();
       render_cur ();
       refresh_statusbar ()
   | _ -> ());
  Main.run board;
  Kernel.shutdown kernel
