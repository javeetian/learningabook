open Styles
open Locale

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
let toc_room : Bogue.Layout.t option ref = ref None

(** 获取全书文本 *)
let get_book_text (kernel : Kernel.t) : string =
  let ctx = Kernel.get_ctx kernel in
  match ctx.Plugin_intf.current_book with
  | None -> Locale.tr "welcome"
  | Some _ ->
      match Kernel.request kernel "Reader" "get_all_text" with
      | Some text when text <> "" -> text
      | _ -> Locale.tr "loading"

(** 排版全书 *)
let corrected_pages : int array ref = ref [||]

(* 懒加载排版缓存 *)
let ch_texts_cache : string array ref = ref [||]
let ch_pages_cache : (Engine.page list) option array ref = ref [||]
let ch_page_offset : int array ref = ref [||]  (* 每章在 engine_pages 中的起始 0-based 索引 *)

(** 排版单章，更新全局状态 *)
let layout_chapter (i : int) : unit =
  if i >= 0 && i < Array.length !ch_texts_cache then begin
    match !engine_font, !engine_canvas with
    | Some font, Some canvas ->
        let max_w = max 100 (canvas.Engine.width - 20) in
        let vp_h = canvas.Engine.height in
        let text = !ch_texts_cache.(i) in
        let lines = Engine.layout_text font ~max_width:max_w text in
        let pages = Engine.paginate ~lines ~viewport_height:vp_h in
        let insert_at = ref 0 in
        for j = 0 to i - 1 do
          match !ch_pages_cache.(j) with
          | Some prev_pages -> insert_at := !insert_at + List.length prev_pages
          | None -> ()
        done;
        let old_len = match !ch_pages_cache.(i) with Some p -> List.length p | None -> 0 in
        let before = List.filteri (fun idx _ -> idx < !insert_at) !engine_pages in
        let after = List.filteri (fun idx _ -> idx >= !insert_at + old_len) !engine_pages in
        engine_pages := before @ pages @ after;
        !ch_pages_cache.(i) <- Some pages;
        let offset = ref 0 in
        let new_offsets = Array.make (Array.length !ch_texts_cache) 0 in
        let new_corrected = Array.make (Array.length !ch_texts_cache) 0 in
        for j = 0 to Array.length !ch_texts_cache - 1 do
          new_offsets.(j) <- !offset;
          new_corrected.(j) <- !offset + 1;
          (match !ch_pages_cache.(j) with
           | Some p -> offset := !offset + List.length p
           | None -> offset := !offset + 2)
        done;
        ch_page_offset := new_offsets;
        corrected_pages := new_corrected
    | _ -> ()
  end

(* 后台 UI 刷新函数引用 *)
let bg_update_ref : (unit -> unit) ref = ref (fun () -> ())

(** 全书排版：加载文本缓存，排版第一章，启动后台排版 *)
let do_full_layout () =
  let old_total = List.length !engine_pages in
  let saved_page = if old_total > 0 then !engine_cur_page
    else match !db_ref, !kernel_ref with
      | Some d, Some k ->
          let ctx = Kernel.get_ctx k in
          let book_id = match ctx.Plugin_intf.current_book with
            | Some b -> b.Plugin_intf.id | None -> "" in
          if book_id <> "" then
            match Db.load_setting d ("page_" ^ book_id) with
            | Some s -> (try int_of_string s with _ -> 0) | None -> 0
          else 0
      | _ -> 0 in
  match !kernel_ref with
  | Some kernel ->
      (match Kernel.request kernel "Reader" "get_chapter_texts" with
       | Some json ->
           (try
              let toc = Yojson.Basic.from_string json in
              match toc with
              | `List chapters ->
                  let texts = List.filter_map (fun ch ->
                    match ch with `String s -> Some s | _ -> None
                  ) chapters in
                  let n = List.length texts in
                  ch_texts_cache := Array.of_list texts;
                  ch_pages_cache := Array.make n None;
                  ch_page_offset := Array.make n 0;
                  engine_pages := [];
                  corrected_pages := Array.make n 0;
                  if n > 0 then begin
                    layout_chapter 0;
                    let target_ch = if saved_page > 0 && (match !ch_pages_cache.(0) with Some p -> List.length p > 0 | None -> false) then
                      let ch0_pages = match !ch_pages_cache.(0) with Some p -> List.length p | None -> 1 in
                      min (saved_page / (max 1 ch0_pages)) (n - 1)
                    else 0 in
                    let rec bg_layout j =
                      if j < n then begin
                        layout_chapter j;
                        !bg_update_ref ();
                        ignore (Bogue.Timeout.add 30 (fun () -> bg_layout (j + 1)))
                      end
                    in
                    if target_ch > 1 then begin
                      layout_chapter target_ch;
                      !bg_update_ref ();
                      ignore (Bogue.Timeout.add 10 (fun () -> bg_layout 1))
                    end else
                      ignore (Bogue.Timeout.add 100 (fun () -> bg_layout 1))
                  end;
                  let total = List.length !engine_pages in
                  if total > 0 then
                    engine_cur_page := min saved_page (max 0 (total - 1))
              | _ -> ()
           with _ -> ())
       | None -> ())
  | None -> ()



(** 渲染当前页 *)
let render_cur () =
  match !engine_font, !engine_canvas with
  | Some font, Some canvas ->
      let theme_mode = match !kernel_ref with
        | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
        | None -> `Light
      in
      let theme = Styles.get_theme theme_mode in
      let (tr, tg, tb) = theme.Styles.text_color in
      let color = Tsdl.Sdl.Color.create ~r:tr ~g:tg ~b:tb ~a:255 in
      let (br, bg, bb) = theme.Styles.bg_color in
      (try Engine.set_canvas_bg canvas br bg bb with _ -> ());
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
            let fmt = Scanf.format_from_string (Locale.tr "status.page") "%d %d %s %s" in
            Printf.sprintf fmt
              cur total book.Plugin_intf.title book.Plugin_intf.author
        | None -> Locale.tr "status.no_book" in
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
    (match !db_ref, !kernel_ref with
     | Some d, Some k ->
         let ctx = Kernel.get_ctx k in
         let book_id = match ctx.Plugin_intf.current_book with
           | Some b -> b.Plugin_intf.id | None -> "" in
         if book_id <> "" then Db.save_setting d ("page_" ^ book_id) (string_of_int new_page)
     | _ -> ());
    (match !kernel_ref with
     | Some kernel -> Kernel.go_to_page kernel (new_page + 1)
     | None -> ())
  end

(** 跳转到指定页，如果目标章节未排版则立即排版 *)
let go_page_abs page =
  let total = List.length !engine_pages in
  if total = 0 then () else
  let new_page = page - 1 in
  if new_page >= 0 && new_page < total then begin
    (* 找到目标页属于哪个章节，未排版则立即排版 *)
    let ch_idx = ref (-1) in
    for i = Array.length !ch_page_offset - 1 downto 0 do
      if !ch_page_offset.(i) <= new_page then (ch_idx := i; ())
    done;
    (match !ch_idx with
     | i when i >= 0 && i < Array.length !ch_pages_cache ->
         if !ch_pages_cache.(i) = None then layout_chapter i
     | _ -> ());
    engine_cur_page := new_page;
    render_cur ();
    refresh_statusbar ();
    (match !db_ref, !kernel_ref with
     | Some d, Some k ->
         let ctx = Kernel.get_ctx k in
         let book_id = match ctx.Plugin_intf.current_book with
           | Some b -> b.Plugin_intf.id | None -> "" in
         if book_id <> "" then Db.save_setting d ("page_" ^ book_id) (string_of_int new_page)
     | _ -> ());
    (match !kernel_ref with
     | Some kernel -> Kernel.go_to_page kernel (new_page + 1)
     | None -> ())
  end

(* ── 目录栏 ── *)

(** TOC 条目 *)
type toc_item = {
  toc_title : string;
  toc_page  : int;
  toc_depth : int;
  toc_has_children : bool;
}

(** 折叠状态：key = toc 索引, value = true 表示已折叠 *)
let toc_collapsed : (int, bool) Hashtbl.t = Hashtbl.create 32

(** 前向声明，稍后由 refresh_toc 填充 *)
let do_refresh_toc : (unit -> unit) ref = ref (fun () -> ())
let do_refresh_menubar : (unit -> unit) ref = ref (fun () -> ())

(** TOC 布局引用 *)
let toc_layout_ref : Bogue.Layout.t option ref = ref None
let toc_clip_height : int ref = ref 530
let menubar_ref : Bogue.Layout.t option ref = ref None
let topbar_ref : Bogue.Layout.t option ref = ref None

(** 解析 TOC JSON 并构建带层级和折叠的目录 *)
let build_toc () : Bogue.Layout.t =
  let open Bogue in
  let items = match !kernel_ref with
    | Some kernel ->
        (match Kernel.request kernel "Reader" "get_toc" with
         | Some json ->
             (try
                let toc = Yojson.Basic.from_string json in
                match toc with
                | `List chapters ->
                    let idx = ref (-1) in
                    let entries = List.filter_map (fun ch ->
                      incr idx;
                      let i = !idx in
                      match ch with
                      | `Assoc fields ->
                          let title = ref "?" in
                          let page = ref 1 in
                          let depth = ref 0 in
                          List.iter (fun (k, v) ->
                            match k, v with
                            | "title", `String s -> title := s
                            | "page", `Int n -> page := n
                            | "depth", `Int d -> depth := d
                            | _ -> ()
                          ) fields;
                          let real_page =
                            if i < Array.length !corrected_pages then !corrected_pages.(i)
                            else !page in
                          Some { toc_title = !title; toc_page = real_page;
                                 toc_depth = !depth; toc_has_children = false }
                      | _ -> None
                    ) chapters in
                    (* 计算哪些条目有子节点（后面有深度更大的条目） *)
                    let entries = List.mapi (fun i e ->
                      let has_children = ref false in
                      (try
                         for j = i + 1 to List.length entries - 1 do
                           let next = List.nth entries j in
                           if next.toc_depth > e.toc_depth then has_children := true
                           else if next.toc_depth <= e.toc_depth then raise Not_found
                         done
                       with Not_found -> ());
                      { e with toc_has_children = !has_children }
                    ) entries in
                    (* 构建可见条目列表（跳过被折叠隐藏的条目） *)
                    let rec visible acc i entries =
                      if i >= List.length entries then List.rev acc
                      else
                        let e = List.nth entries i in
                        let is_collapsed = match Hashtbl.find_opt toc_collapsed i with
                          | Some true -> true | _ -> false in
                        if is_collapsed then begin
                          (* 跳过所有更深层的子条目 *)
                          let rec skip j =
                            if j >= List.length entries then j
                            else if (List.nth entries j).toc_depth > e.toc_depth then
                              skip (j + 1)
                            else j
                          in
                          visible (e :: acc) (skip (i + 1)) entries
                        end else
                          visible (e :: acc) (i + 1) entries
                    in
                    let visible_entries = visible [] 0 entries in
                    (* 构建控件 *)
                    List.mapi (fun vi e ->
                      let indent_str = String.make (e.toc_depth * 2) ' ' in
                      let prefix = if e.toc_has_children then
                        (if Hashtbl.find_opt toc_collapsed vi |> Option.value ~default:false
                        then "▶ " else "▼ ")
                      else indent_str in
                      let label = prefix ^ e.toc_title in
                      let btn = Widget.button ~kind:Button.Trigger label
                        ~action:(fun _ ->
                          if e.toc_has_children then begin
                            Hashtbl.replace toc_collapsed vi
                              (not (Hashtbl.find_opt toc_collapsed vi
                                    |> Option.value ~default:false));
                            !do_refresh_toc ()
                          end else
                            go_page_abs e.toc_page
                        ) in
                      Layout.resident ~name:("toc_item_" ^ string_of_int vi) btn
                    ) visible_entries
                | _ -> []
              with _ -> [])
         | None -> [])
    | None -> []
  in
  if items = [] then
    Layout.resident ~name:"toc_placeholder" (Widget.label (Locale.tr "sidebar.toc"))
  else
    let toc_list = Layout.tower ~name:"toc_list" ~sep:1 items in
   Layout.make_clip ~w:200 ~h:!toc_clip_height ~scrollbar:true toc_list

(** 刷新目录栏（打开新书后调用） *)
let refresh_toc () =
  let open Bogue in
  match !toc_layout_ref with
  | Some old_toc ->
      let new_toc = build_toc () in
      let _ = Layout.replace_room ~by:new_toc old_toc in
      toc_layout_ref := Some new_toc
  | None -> ()

let () = do_refresh_toc := refresh_toc

(* ── 菜单栏 ── *)
let build_menubar (kernel : Kernel.t) : Bogue.Layout.t =
  let open Bogue in
  let file_menu : Menu.entry list = [
    { Menu.label = Menu.Text (Locale.tr "menu.open");
      Menu.content = Menu.Action (fun () ->
        let default_dir = match !db_ref with
          | Some db ->
              (match Db.load_setting db "last_dir" with
               | Some d when Sys.file_exists d && Sys.is_directory d -> d
               | _ -> (try Sys.getenv "HOME" with Not_found -> "/"))
          | None -> (try Sys.getenv "HOME" with Not_found -> "/")
        in
        File.select_file default_dir (fun path ->
          let book : Plugin_intf.book_handle = {
            Plugin_intf.id = Digest.to_hex (Digest.string path);
            Plugin_intf.title = Filename.basename path;
            Plugin_intf.author = Locale.tr "default.author";
            Plugin_intf.file_path = path;
            Plugin_intf.total_pages = 1;
          } in
          Kernel.open_book kernel book;
          (match !db_ref with
           | Some d ->
               Db.save_setting d "last_file" path;
               Db.save_setting d "last_dir" (Filename.dirname path)
           | None -> ());
          do_full_layout ();
          render_cur ();
          refresh_statusbar ();
          refresh_toc ())) };
    { Menu.label = Menu.Text (Locale.tr "menu.close");
      Menu.content = Menu.Action (fun () -> Kernel.shutdown kernel; exit 0) };
  ] in
  let entries : Menu.entry list = [
    { Menu.label = Menu.Text (Locale.tr "menu.file"); Menu.content = Menu.Flat file_menu };
    { Menu.label = Menu.Text (Locale.tr "menu.mode");
      Menu.content = Menu.Flat [
        { Menu.label = Menu.Text (Locale.tr "mode.reading");
          Menu.content = Menu.Action (fun () -> ()) };
        { Menu.label = Menu.Text (Locale.tr "mode.notetaking");
          Menu.content = Menu.Action (fun () -> ()) };
        { Menu.label = Menu.Text (Locale.tr "mode.classroom");
          Menu.content = Menu.Action (fun () -> ()) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.language");
      Menu.content = Menu.Flat [
        { Menu.label = Menu.Text "English";
          Menu.content = Menu.Action (fun () ->
            Locale.set_lang En;
            (match !db_ref with Some d -> Db.save_setting d "language" "en" | None -> ());
            !do_refresh_menubar ();
            refresh_statusbar ();
            refresh_toc ()) };
        { Menu.label = Menu.Text "中文";
          Menu.content = Menu.Action (fun () ->
            Locale.set_lang Zh;
            (match !db_ref with Some d -> Db.save_setting d "language" "zh" | None -> ());
            !do_refresh_menubar ();
            refresh_statusbar ();
            refresh_toc ()) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.theme");
      Menu.content = Menu.Flat [
        { Menu.label = Menu.Text (Locale.tr "toolbar.light");
          Menu.content = Menu.Action (fun () -> Kernel.toggle_theme kernel; render_cur ()) };
        { Menu.label = Menu.Text (Locale.tr "toolbar.dark");
          Menu.content = Menu.Action (fun () -> Kernel.toggle_theme kernel; render_cur ()) };
      ] };
    { Menu.label = Menu.Text (Locale.tr "menu.settings");
      Menu.content = Menu.Flat [] };
    { Menu.label = Menu.Text (Locale.tr "menu.help");
      Menu.content = Menu.Flat [
        { Menu.label = Menu.Text (Locale.tr "menu.about");
          Menu.content = Menu.Action (fun () -> ()) };
      ] };
  ] in
  Menu.bar entries

(* ── 工具栏 ── *)
let build_toolbar (kernel : Kernel.t) : Bogue.Layout.t =
  let open Bogue in
  let prev_btn = Widget.button ~kind:Button.Trigger (Locale.tr "toolbar.prev")
      ~action:(fun _ -> go_page (-1)) in
  let next_btn = Widget.button ~kind:Button.Trigger (Locale.tr "toolbar.next")
      ~action:(fun _ -> go_page 1) in
  let reflow_btn = Widget.button ~kind:Button.Trigger (Locale.tr "toolbar.reflow")
      ~action:(fun _ -> do_full_layout (); render_cur ()) in
  let theme_btn = Widget.button ~kind:Button.Switch (Locale.tr "toolbar.dark")
      ~action:(fun _ -> Kernel.toggle_theme kernel) in
  Layout.flat_of_w ~name:"toolbar" ~sep:4 ~h:toolbar_height
    [prev_btn; next_btn; reflow_btn; theme_btn]

(* ── 状态栏 ── *)
let build_statusbar (_kernel : Kernel.t) : Bogue.Layout.t =
  let open Bogue in
  let room = Layout.resident ~h:statusbar_height (Widget.label (Locale.tr "status.no_book")) in
  statusbar_room := Some room;
  room

(* ── 主体 ── *)
let build_body (_kernel : Kernel.t) (state : window_state) : Bogue.Layout.t =
  let open Bogue in
  let left_panel =
    if not state.left_visible then None
    else
      let toc = build_toc () in
      toc_room := Some toc;
      toc_layout_ref := Some toc;
      Some toc
  in
  let canvas = Engine.create_canvas ~width:800 ~height:560 () in
  engine_canvas := Some canvas;
  let room = Layout.resident ~name:"reader_area" (Engine.widget canvas) in
  reader_room := Some room;
  let right_panel =
    if not state.right_visible then None
    else Some (Layout.resident ~name:"right_sidebar" ~w:200 ~h:560 (Widget.label (Locale.tr "sidebar.notes")))
  in
  let rooms = List.filter_map (fun x -> x) [left_panel; Some room; right_panel] in
  Layout.flat ~name:"main_body" ~sep:2 rooms

let build_layout (kernel : Kernel.t) (state : window_state) : Bogue.Layout.t =
  let open Bogue in
  let menu = build_menubar kernel in
  menubar_ref := Some menu;
  Layout.set_width menu 400;
  Layout.disable_resize menu;
  let filler = Space.hfill () in
  let top_bar = Layout.flat ~name:"top_bar" ~sep:0 [menu; filler] in
  topbar_ref := Some top_bar;
  let layout = Layout.tower ~name:"root" ~sep:0 ~margins:0 [
    top_bar;
    (* build_toolbar kernel; *)
    build_body kernel state;
    build_statusbar kernel;
  ] in
  Layout.set_size ~keep_resize:true layout ~w:1200 ~h:650;
  layout

(** 语言切换后刷新菜单栏 *)
let refresh_menubar () =
  let open Bogue in
  match !kernel_ref, !menubar_ref with
  | Some kernel, Some old_menu ->
      let new_menu = build_menubar kernel in
      Layout.set_width new_menu 400;
      Layout.disable_resize new_menu;
      let _ = Layout.replace_room ~by:new_menu old_menu in
      menubar_ref := Some new_menu
  | _ -> ()

let () = do_refresh_menubar := refresh_menubar
let () = bg_update_ref := (fun () -> render_cur (); refresh_statusbar (); refresh_toc ())

let run_app (kernel : Kernel.t) (db : Db.t) : unit =
  let open Bogue in
  kernel_ref := Some kernel;
  db_ref := Some db;
  (* 设置 Bogue 界面字体为支持中文的字体 *)
  Theme.set_label_font Engine.default_font_path;
  Theme.set_text_font Engine.default_font_path;
  engine_font := Some (Engine.open_font ~size:18 Engine.default_font_path);
  (* 自动打开上次文件 —— 在 build_layout 之前，确保目录栏能获取到章节数据 *)
  let has_book = match Db.load_setting db "last_file" with
    | Some path when Sys.file_exists path ->
        let book : Plugin_intf.book_handle = {
          Plugin_intf.id = Digest.to_hex (Digest.string path);
          Plugin_intf.title = Filename.basename path;
          Plugin_intf.author = Locale.tr "default.author";
          Plugin_intf.file_path = path;
          Plugin_intf.total_pages = 1;
        } in
        Kernel.open_book kernel book;
        true
    | _ -> false
  in
  (* 提前创建 canvas 并排版，确保 build_toc 拿到正确的章节页码 *)
  let tmp_canvas = Engine.create_canvas ~width:800 ~height:560 () in
  engine_canvas := Some tmp_canvas;
  if has_book then do_full_layout ();
  let state = {
    mode = Reading;
    left_visible = true;
    right_visible = false;
    left_width = 200;
    right_width = 200;
  } in
  let layout = build_layout kernel state in
  let shortcuts = Main.shortcuts_empty () in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.pageup (fun _ -> go_page (-1)) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.pagedown (fun _ -> go_page 1) in
  let board = Main.of_layout ~shortcuts layout in
  (* 窗口 resize 防抖：拖动结束后 300ms 再重排 *)
  let resize_timeout : Timeout.t option ref = ref None in
  (match !reader_room with
   | Some room ->
       Layout.on_resize room (fun () ->
         let w = Layout.width room in
         let h = Layout.height room in
         (match !engine_canvas with
          | Some canvas when w > 0 && h > 0 ->
              canvas.Engine.width <- w;
              canvas.Engine.height <- h;
              toc_clip_height := h
          | _ -> ());
         (match !resize_timeout with Some t -> Timeout.cancel t | None -> ());
         resize_timeout := Some (Timeout.add 300 (fun () ->
           resize_timeout := None;
           do_full_layout ();
           render_cur ();
           refresh_statusbar ();
           refresh_toc ())))
   | None -> ());
  if has_book then begin
    render_cur ();
    refresh_statusbar ();
    refresh_toc ()
  end;
  Main.run board;
  Kernel.shutdown kernel
