open Styles

type layout_mode = Reading | NoteTaking | Classroom

type window_state = {
  mutable mode : layout_mode;
  mutable left_visible : bool;
  mutable right_visible : bool;
  mutable left_width : int;
  mutable right_width : int;
}

(* ── 全局引用 ── *)
let reader_label : Bogue.Widget.t option ref = ref None
let statusbar_room : Bogue.Layout.t option ref = ref None
let kernel_ref : Kernel.t option ref = ref None
let reader_room : Bogue.Layout.t option ref = ref None

(** 获取当前页内容文本 *)
let get_page_text (kernel : Kernel.t) =
  let ctx = Kernel.get_ctx kernel in
  match ctx.Plugin_intf.current_book with
  | None -> "Welcome to Learning A Book\n\nOpen an EPUB file via File -> Open..."
  | Some _book ->
      let page = ctx.Plugin_intf.current_page in
      match Kernel.request kernel "Reader" (Printf.sprintf "get_page_content:%d" page) with
      | Some text -> text
      | None -> "(loading...)"

(** 刷新 UI *)
let refresh_ui () =
  let open Bogue in
  match !kernel_ref with
  | None -> ()
  | Some kernel ->
      let ctx = Kernel.get_ctx kernel in
      (match !reader_label with
       | Some w ->
           Widget.set_text w (get_page_text kernel);
           Widget.update w
       | None -> ());
      (match !statusbar_room with
       | Some room ->
           let info = match ctx.Plugin_intf.current_book with
             | Some book ->
                 Printf.sprintf "Page %d / %d   %s — %s"
                   ctx.Plugin_intf.current_page book.Plugin_intf.total_pages
                   book.Plugin_intf.title book.Plugin_intf.author
             | None -> "No book opened" in
           let w = Layout.widget room in
           Widget.set_text w info;
           Widget.update w
       | None -> ())

let go_page (delta : int) =
  match !kernel_ref with
  | None -> ()
  | Some kernel ->
      let ctx = Kernel.get_ctx kernel in
      let new_page = ctx.Plugin_intf.current_page + delta in
      if new_page >= 1 then
        Kernel.go_to_page kernel new_page;
      refresh_ui ()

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
          refresh_ui ())) };
    { Menu.label = Menu.Text "Close";
      Menu.content = Menu.Action (fun () -> Kernel.shutdown kernel; exit 0) };
  ] in
  let view_menu : Menu.entry list = [
    { Menu.label = Menu.Text "Reading Mode"; Menu.content = Menu.Action (fun () -> ()) };
    { Menu.label = Menu.Text "Notes Mode"; Menu.content = Menu.Action (fun () -> ()) };
    { Menu.label = Menu.Text "Classroom Mode"; Menu.content = Menu.Action (fun () -> ()) };
  ] in
  let plugin_items = Kernel.collect_menu_items kernel in
  let entries : Menu.entry list = [
    { Menu.label = Menu.Text "File";  Menu.content = Menu.Flat file_menu };
    { Menu.label = Menu.Text "View";  Menu.content = Menu.Flat view_menu };
  ] in
  let entries = if plugin_items <> [] then
    let plugin_entries : Menu.entry list =
      List.map (fun (name, action) ->
        { Menu.label = Menu.Text name; Menu.content = Menu.Action action }
      ) plugin_items in
    entries @ [{ Menu.label = Menu.Text "Plugins"; Menu.content = Menu.Flat plugin_entries }]
  else entries in
  Menu.bar entries

(* ── 工具栏 ── *)
let build_toolbar (kernel : Kernel.t) : Bogue.Layout.t =
  let open Bogue in
  let prev_btn = Widget.button ~kind:Button.Trigger "< Prev"
      ~action:(fun (_ : bool) -> go_page (-1)) in
  let next_btn = Widget.button ~kind:Button.Trigger "Next >"
      ~action:(fun (_ : bool) -> go_page 1) in
  let theme_btn = Widget.button ~kind:Button.Switch "Dark"
      ~action:(fun (_ : bool) -> Kernel.toggle_theme kernel) in
  let plugin_btns = Kernel.collect_toolbar_buttons kernel in
  let plugin_widgets : Widget.t list =
    List.map (fun (name, action) ->
      Widget.button ~kind:Button.Trigger name
        ~action:(fun (_ : bool) -> action ())
    ) plugin_btns in
  let buttons = prev_btn :: next_btn :: theme_btn :: plugin_widgets in
  Layout.flat_of_w ~name:"toolbar" ~sep:4 ~h:toolbar_height buttons

(* ── 状态栏 ── *)
let build_statusbar (kernel : Kernel.t) : Bogue.Layout.t =
  let open Bogue in
  let ctx = Kernel.get_ctx kernel in
  let info = match ctx.Plugin_intf.current_book with
    | Some book ->
        Printf.sprintf "Page %d / %d   %s — %s"
          ctx.Plugin_intf.current_page book.Plugin_intf.total_pages
          book.Plugin_intf.title book.Plugin_intf.author
    | None -> "No book opened" in
  let room = Layout.resident ~h:statusbar_height (Widget.label info) in
  statusbar_room := Some room;
  room

(* ── 主体 ── *)
let build_body (kernel : Kernel.t) (state : window_state) : Bogue.Layout.t =
  let open Bogue in
  let left_panel =
    if not state.left_visible then None else
      match Kernel.collect_sidebar_widgets kernel with
      | [] -> None
      | (_, first_layout) :: _ ->
          let _ = Layout.set_width first_layout state.left_width in
          Some first_layout
  in
  let center_area =
    let text = get_page_text kernel in
    let label = Widget.verbatim text in
    reader_label := Some label;
    let room = Layout.resident ~name:"reader_area" label in
    reader_room := Some room;
    room
  in
  let right_panel =
    if not state.right_visible then None else None
  in
  let rooms = List.filter_map (fun x -> x) [left_panel; Some center_area; right_panel] in
  Layout.flat ~name:"main_body" ~sep:2 rooms

let build_layout (kernel : Kernel.t) (state : window_state) : Bogue.Layout.t =
  let open Bogue in
  let menubar = build_menubar kernel in
  let toolbar = build_toolbar kernel in
  let body = build_body kernel state in
  let statusbar = build_statusbar kernel in
  let layout = Layout.tower ~name:"root" ~sep:0 ~margins:0 [
    menubar;
    toolbar;
    body;
    statusbar;
  ] in
  Layout.set_size layout ~w:800 ~h:600;
  layout

(** 窗口 resize 回调 *)
let on_resize (_kernel : Kernel.t) (_width : int) (_height : int) =
  (* TODO: 阶段二 — 用新尺寸重新分页 *)
  ()

let run_app (kernel : Kernel.t) : unit =
  let open Bogue in
  kernel_ref := Some kernel;
  let state = {
    mode = Reading;
    left_visible = true;
    right_visible = true;
    left_width = default_leftbar_width;
    right_width = default_rightbar_width;
  } in
  let layout = build_layout kernel state in
  let shortcuts0 = Main.shortcuts_empty () in
  let shortcuts1 = Main.shortcuts_add shortcuts0 Tsdl.Sdl.K.pageup (fun _board -> go_page (-1)) in
  let shortcuts = Main.shortcuts_add shortcuts1 Tsdl.Sdl.K.pagedown (fun _board -> go_page 1) in
  let on_user_event (ev : Tsdl.Sdl.event) =
    if Tsdl.Sdl.Event.(get ev typ) = Tsdl.Sdl.Event.window_event then begin
      let ev_id = Tsdl.Sdl.Event.(get ev window_event_id) in
      if ev_id = Tsdl.Sdl.Event.window_event_resized
         || ev_id = Tsdl.Sdl.Event.window_event_size_changed then begin
        let w = Int32.to_int (Tsdl.Sdl.Event.(get ev window_data1)) in
        let h = Int32.to_int (Tsdl.Sdl.Event.(get ev window_data2)) in
        on_resize kernel w h
      end
    end in
  let board = Main.of_layout ~shortcuts ~on_user_event layout in
  Main.run board;
  Kernel.shutdown kernel
