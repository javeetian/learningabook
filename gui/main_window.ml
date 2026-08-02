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
let top_bg_room_ref : Bogue.Layout.t option ref = ref None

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

(* ── 字体选择器 ── *)

let font_popup_ref : Bogue.Layout.t option ref = ref None
let font_popup_screen_ref : Bogue.Layout.t option ref = ref None

(** 应用字体：仅更新阅读区 engine 字体，不影响 UI 字体 *)
let apply_font path =
  match !kernel_ref, !db_ref with
  | Some _kernel, Some db ->
      (try
         let new_font = Engine.open_font ~size:18 path in
         engine_font := Some new_font;
         Db.save_setting db "font_path" path;
         do_full_layout ();
         render_cur ();
         refresh_statusbar ();
         refresh_toc ()
       with e ->
         Printf.eprintf "[font] Failed to apply font %s: %s\n%!" path (Printexc.to_string e))
  | _ -> ()

(** 关闭字体选择弹窗 *)
let close_font_popup () =
  let open Bogue in
  (match !font_popup_ref with
   | Some popup ->
       Layout.hide popup;
       Layout.fade_out ~hide:true popup
   | _ -> ());
  (match !font_popup_screen_ref with
   | Some screen ->
       Layout.hide screen;
       Layout.fade_out ~hide:true screen
   | _ -> ())

(** 显示字体选择弹窗 *)
let show_font_chooser () =
  let open Bogue in
  let raw_fonts = Engine.list_system_fonts () in
  (* 顶部加入系统默认和内置字体 *)
  let raw_fonts = ("系统默认", Engine.default_font_path) :: raw_fonts in
  (* 添加 assets/fonts/ 中已复制到数据目录的内置字体（跨平台统一外观） *)
  let raw_fonts =
    let fonts_dir = Filename.concat (Engine.get_data_dir ()) "fonts" in
    if Sys.file_exists fonts_dir && Sys.is_directory fonts_dir then
      try
        let files = Array.to_list (Sys.readdir fonts_dir) in
        let font_files = List.filter (fun f ->
          let lower = String.lowercase_ascii f in
          Filename.check_suffix lower ".ttf"
          || Filename.check_suffix lower ".ttc"
          || Filename.check_suffix lower ".otf"
        ) files in
        let bundled = List.map (fun f ->
          (f, Filename.concat fonts_dir f)
        ) font_files in
        raw_fonts @ bundled
      with Sys_error _ -> raw_fonts
    else raw_fonts
  in
  if raw_fonts = [] then (
    File.select_file "C:/Windows/Fonts" (fun path ->
      apply_font path)
  ) else
    (* 将系统字体文件名映射为更友好的显示名（尤其是中文字体） *)
    let display_name (filename, _path) =
      let lower = String.lowercase_ascii filename in
      (* 常见中文字体的文件名 → 显示名映射 *)
      if lower = "msyh" || lower = "msyhbd" then "微软雅黑 (" ^ filename ^ ")"
      else if lower = "simsun" then "宋体 (" ^ filename ^ ")"
      else if lower = "simhei" then "黑体 (" ^ filename ^ ")"
      else if lower = "simkai" then "楷体 (" ^ filename ^ ")"
      else if lower = "simfang" then "仿宋 (" ^ filename ^ ")"
      else if lower = "mingliu" || lower = "mingliub" then "细明体 (" ^ filename ^ ")"
      else if lower = "msgothic" then "MS Gothic (" ^ filename ^ ")"
      else if lower = "msmincho" then "MS Mincho (" ^ filename ^ ")"
      else if lower = "malgun" || lower = "malgunbd" then "Malgun Gothic (" ^ filename ^ ")"
      else filename
    in
    let fonts = List.map (fun (name, path) -> (display_name (name, path), path)) raw_fonts in
    let font_buttons = List.map (fun (name, path) ->
      let btn = Widget.button ~kind:Button.Trigger name
        ~action:(fun _ ->
          close_font_popup ();
          apply_font path) in
      Layout.resident btn
    ) fonts in
    let content = Layout.tower ~sep:1 font_buttons in
    let clip = Layout.make_clip ~w:370 ~h:400 ~scrollbar:true content in
    let cancel_btn = Widget.button ~kind:Button.Trigger (Locale.tr "font.cancel")
      ~action:(fun _ -> close_font_popup ()) in
    (* 弹窗背景色跟随当前主题，与菜单栏一致 *)
    let popup_bg =
      let theme_mode = match !kernel_ref with
        | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
        | None -> `Light
      in
      let theme = Styles.get_theme theme_mode in
      let (r, g, b) = theme.Styles.sidebar_bg in
      Layout.opaque_bg (r, g, b)
    in
    let popup = Layout.tower ~sep:8 ~margins:8 ~name:"font_popup"
        ~background:popup_bg [
      Layout.resident (Widget.label ~size:16 (Locale.tr "font.select"));
      clip;
      Layout.resident cancel_btn
    ] in
    (match !topbar_ref with
     | Some topbar ->
         let house = Layout.top_house topbar in
         let screen = Popup.attach house popup in
         font_popup_ref := Some popup;
         font_popup_screen_ref := Some screen
     | None -> ())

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
      Menu.content = Menu.Flat [
        { Menu.label = Menu.Text (Locale.tr "menu.font");
          Menu.content = Menu.Action (fun () -> show_font_chooser ()) };
      ] };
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
(** 侧边栏分隔竖线 *)
let separator_line ~h () =
  let open Bogue in
  let sep = Widget.box ~w:1 ~h
      ~style:(Style.of_bg (Style.opaque_bg (200, 200, 200))) () in
  Layout.resident ~name:"separator" sep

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
  let right_panel =
    if not state.right_visible then None
    else Some (Layout.resident ~name:"right_sidebar" ~w:200 ~h:560 (Widget.label (Locale.tr "sidebar.notes")))
  in
  (* 阅读区宽度 = 窗口宽度 - 侧边栏 - 分隔线 *)
  let left_w = if state.left_visible then state.left_width + 1 else 0 in
  let right_w = if state.right_visible then state.right_width + 1 else 0 in
  let canvas_w = max 400 (1200 - left_w - right_w) in
  let canvas = Engine.create_canvas ~width:canvas_w ~height:560 () in
  engine_canvas := Some canvas;
  let room = Layout.resident ~name:"reader_area" (Engine.widget canvas) in
  reader_room := Some room;
  (* 用分隔竖线分隔面板 *)
  let sep () = separator_line ~h:560 () in
  let rooms = match left_panel, right_panel with
    | Some l, Some r -> [l; sep (); room; sep (); r]
    | Some l, None   -> [l; sep (); room]
    | None, Some r   -> [room; sep (); r]
    | None, None     -> [room]
  in
  Layout.flat ~name:"main_body" ~sep:0 rooms

let build_layout (kernel : Kernel.t) (state : window_state) : Bogue.Layout.t =
  let open Bogue in
  let menu = build_menubar kernel in
  menubar_ref := Some menu;
  Layout.disable_resize menu;
  let menu_h = Layout.height menu + 12 in
  (* 灰色背景 box + 菜单+fill 叠加 *)
  let top_bg = Widget.box ~w:1200 ~h:menu_h
      ~style:(Style.of_bg (Style.opaque_bg (190, 190, 190))) () in
  let top_bg_room = Layout.resident ~name:"top_bg" top_bg in
  top_bg_room_ref := Some top_bg_room;
  let filler = Space.hfill () in
  let top_bar = Layout.flat ~name:"top_bar" ~sep:0 [menu; filler] in
  let top_together = Layout.superpose ~name:"top_with_bg" [top_bg_room; top_bar] in
  topbar_ref := Some top_together;
  let layout = Layout.tower ~name:"root" ~sep:0 ~margins:0 [
    top_together;
    (* build_toolbar kernel; *)
    build_body kernel state;
    build_statusbar kernel;
  ] in
  Layout.set_size ~keep_resize:true layout ~w:1200 ~h:650;
  (* 固定菜单栏高度，背景宽度跟随窗口 *)
  Layout.on_resize top_together (fun () ->
      Layout.set_height ~keep_resize:true top_together menu_h;
      (match !top_bg_room_ref, !topbar_ref with
       | Some bg_room, Some top -> Layout.set_width bg_room (Layout.width top)
       | _ -> ()));
  layout

(** 语言切换后刷新菜单栏 *)
let refresh_menubar () =
  let open Bogue in
  match !kernel_ref, !menubar_ref with
  | Some kernel, Some old_menu ->
      let new_menu = build_menubar kernel in
      Layout.disable_resize new_menu;
      let _ = Layout.replace_room ~by:new_menu old_menu in
      menubar_ref := Some new_menu
  | _ -> ()

let () = do_refresh_menubar := refresh_menubar
let () = bg_update_ref := (fun () -> render_cur (); refresh_statusbar (); refresh_toc ())

let run_app (kernel : Kernel.t) (db : Db.t) (_ui_font : string option) : unit =
  let open Bogue in
  kernel_ref := Some kernel;
  db_ref := Some db;
  (* Bogue UI 字体使用系统字体（跨平台可靠），assets/fonts/ 内置字体仅供阅读区使用 *)
  Theme.set_label_font Engine.default_font_path;
  Theme.set_text_font Engine.default_font_path;
  (* 阅读区字体使用持久化的选择（或回退到默认字体） *)
  let font_path =
    match Db.load_setting db "font_path" with
    | Some p when Sys.file_exists p -> p
    | _ -> Engine.default_font_path
  in
  Printf.eprintf "[init] Reader font: %s\n%!" font_path;
  (try engine_font := Some (Engine.open_font ~size:18 font_path) with e ->
    Printf.eprintf "[init] Warning: reader font open failed (%s), fallback\n%!"
      (Printexc.to_string e);
    engine_font := Some (Engine.open_font ~size:18 Engine.default_font_path));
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
