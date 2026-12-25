(** 内置 GUI 插件：阅读进度与本次会话统计。

    通过 [Gui_plugin_registry] 注册后，向“工具”菜单与工具栏贡献入口，
    响应书籍打开/关闭、翻页、主题、语言、选区与退出事件，
    并可通过插件间请求查询进度摘要 / 百分比 / 本次会话已读页数。 *)

open Gui_plugin_intf

type session = {
  mutable title : string;
  mutable page : int;
  mutable total : int;
  mutable started_at : float;
  mutable theme : theme_mode;
  mutable lang : Locale.lang;
  mutable selection_chars : int;
  visited : (int, unit) Hashtbl.t;
}

let session = {
  title = "";
  page = 1;
  total = 0;
  started_at = Unix.gettimeofday ();
  theme = `Light;
  lang = "en";
  selection_chars = 0;
  visited = Hashtbl.create 16;
}

let name = "ReadingProgress"
let version = "1.0.0"
let description = "Reading progress and session statistics"
let name_key = None
let description_key = Some "plugin.reading_progress.desc"
let core = false

(** 按 UTF-8 码点统计字符数 *)
let utf8_length (s : string) : int =
  let n = ref 0 in
  String.iter (fun c -> if Char.code c land 0xC0 <> 0x80 then incr n) s;
  !n

let reset_tracking () =
  session.started_at <- Unix.gettimeofday ();
  session.selection_chars <- 0;
  Hashtbl.clear session.visited

let on_gui_load (ctx : gui_context) =
  reset_tracking ();
  session.page <- max 1 (ctx.current_page ());
  session.total <- max 0 (ctx.total_pages ());
  session.theme <- ctx.theme ();
  session.lang <- ctx.language ();
  session.title <-
    (match ctx.current_book () with
     | Some book -> book.Plugin_intf.title
     | None -> "")

let on_gui_unload () = ()

let on_book_open (ctx : gui_context) (book : Plugin_intf.book_handle) =
  let title =
    if String.trim book.Plugin_intf.title <> "" then book.Plugin_intf.title
    else Filename.basename book.Plugin_intf.file_path
  in
  session.title <- title;
  session.page <- max 1 (ctx.current_page ());
  let total = ctx.total_pages () in
  session.total <-
    if total > 0 then total else max 0 book.Plugin_intf.total_pages;
  session.theme <- ctx.theme ();
  session.lang <- ctx.language ();
  reset_tracking ();
  Hashtbl.replace session.visited session.page ()

let on_book_close (_ctx : gui_context) =
  session.title <- "";
  session.page <- 1;
  session.total <- 0;
  reset_tracking ()

let on_page_change (ctx : gui_context) (page : int) =
  let page = max 1 page in
  session.page <- page;
  let total = ctx.total_pages () in
  if total > 0 then session.total <- total;
  Hashtbl.replace session.visited page ()

let on_theme_change (_ctx : gui_context) (theme : theme_mode) =
  session.theme <- theme

let on_language_change (_ctx : gui_context) (lang : Locale.lang) =
  session.lang <- lang

let on_selection (_ctx : gui_context) (text : string)
    (_range : (int * int) option) =
  session.selection_chars <- utf8_length text

let on_app_close (_ctx : gui_context) = ()

let sync_progress (ctx : gui_context) =
  let total = ctx.total_pages () in
  if total > 0 then session.total <- total;
  let page = ctx.current_page () in
  if page > 0 then session.page <- max 1 page

let progress_percent () : int =
  if session.total <= 0 then 0
  else
    let pct = session.page * 100 / session.total in
    max 0 (min 100 pct)

let visited_count () : int = Hashtbl.length session.visited

let format_duration (seconds : int) : string =
  let seconds = max 0 seconds in
  let m = seconds / 60 and s = seconds mod 60 in
  if m > 0 then Printf.sprintf "%dm %02ds" m s else Printf.sprintf "%ds" s

let theme_label = function
  | `Light -> Locale.tr "toolbar.light"
  | `Dark -> Locale.tr "toolbar.dark"
  | `Paper -> Locale.tr "toolbar.paper"
  | `Ocean -> Locale.tr "theme.ocean"
  | `Forest -> Locale.tr "theme.forest"
  | `Custom -> Locale.tr "theme.custom"

let language_label (lang : Locale.lang) : string =
  Locale.display_text (Locale.native_language_name lang)

let line key value = Locale.tr key ^ ": " ^ value

let summary (ctx : gui_context) : string =
  match ctx.current_book () with
  | None -> Locale.tr "plugin.reading_progress.no_book"
  | Some book ->
      sync_progress ctx;
      let total = max 0 session.total in
      let cur = max 1 session.page in
      let title =
        if String.trim book.Plugin_intf.title <> "" then book.Plugin_intf.title
        else if session.title <> "" then session.title
        else Filename.basename book.Plugin_intf.file_path
      in
      let elapsed = int_of_float (Unix.gettimeofday () -. session.started_at) in
      String.concat "\n" [
        line "plugin.reading_progress.book" title;
        line "plugin.reading_progress.page"
          (Printf.sprintf "%d / %d" cur total);
        line "plugin.reading_progress.percent"
          (Printf.sprintf "%d%%" (progress_percent ()));
        line "plugin.reading_progress.visited"
          (string_of_int (visited_count ()));
        line "plugin.reading_progress.session" (format_duration elapsed);
        line "plugin.reading_progress.selection"
          (string_of_int session.selection_chars);
        line "plugin.reading_progress.theme" (theme_label session.theme);
        line "plugin.reading_progress.language" (language_label session.lang);
      ]

let sidebar_truncate (s : string) (max_chars : int) : string =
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

let sidebar_colors = function
  | `Light -> ((240, 240, 240), (40, 40, 40), (70, 130, 190))
  | `Dark -> ((38, 38, 38), (225, 225, 225), (138, 190, 240))
  | `Paper -> ((243, 232, 208), (80, 60, 40), (150, 90, 40))
  | `Ocean | `Forest | `Custom -> ((40, 54, 72), (228, 234, 242), (130, 180, 240))

let sidebar_widget (ctx : gui_context) : Bogue.Layout.t option =
  match ctx.current_book () with
  | None -> None
  | Some book ->
      let open Bogue in
      sync_progress ctx;
      let (_, fg, accent) = sidebar_colors (ctx.theme ()) in
      let w = 170 in
      let line key value =
        Layout.resident ~w ~h:18
          (Widget.label ~size:11 ~align:Draw.Min ~fg:(Draw.opaque fg)
             (sidebar_truncate (Locale.tr key ^ ": " ^ value) 26))
      in
      let raw_title = String.trim book.Plugin_intf.title in
      let title_text =
        if raw_title <> "" then raw_title
        else Filename.basename book.Plugin_intf.file_path
      in
      let title =
        Layout.resident ~w ~h:20
          (Widget.label ~size:12 ~align:Draw.Min ~fg:(Draw.opaque accent)
             (sidebar_truncate title_text 24))
      in
      let total = max 0 session.total in
      let elapsed = int_of_float (Unix.gettimeofday () -. session.started_at) in
      let rows = [
        title;
        line "plugin.reading_progress.page"
          (Printf.sprintf "%d / %d" (max 1 session.page) total);
        line "plugin.reading_progress.percent"
          (Printf.sprintf "%d%%" (progress_percent ()));
        line "plugin.reading_progress.visited"
          (string_of_int (visited_count ()));
        line "plugin.reading_progress.session" (format_duration elapsed);
        line "plugin.reading_progress.selection"
          (string_of_int session.selection_chars);
        line "plugin.reading_progress.theme" (theme_label session.theme);
        line "plugin.reading_progress.language" (language_label session.lang);
      ] in
      Some
        (Layout.tower ~name:"reading_progress_plugin_sidebar" ~sep:4
           ~hmargin:0 ~vmargin:2 ~align:Draw.Min rows)

let shortcuts (_ctx : gui_context) : shortcut_item list = []
let selection_menu_items (_ctx : gui_context)
    (_sel : selection_menu_context) : selection_menu_item list = []
let selection_menu_sections (_ctx : gui_context)
    (_sel : selection_menu_context) : (int * Bogue.Layout.t) list = []
let right_sidebar_tabs (_ctx : gui_context) : right_sidebar_tab list = []

let menu_items (_ctx : gui_context) : menu_item list =
  [ { mi_id = "reading-progress";
      mi_label = Locale.tr "plugin.reading_progress.menu";
      mi_section = Menu_tools;
      mi_order = 10;
      mi_enabled = None;
      mi_action = (fun ctx -> ctx.show_info (summary ctx)) } ]

let toolbar_items (_ctx : gui_context) : toolbar_item list =
  [ { ti_id = "reading-progress";
      ti_label = Locale.tr "plugin.reading_progress.toolbar";
      ti_order = 10;
      ti_visible = Some (fun _ -> true);
      ti_active = Some (fun ctx ->
        match ctx.current_book () with
        | Some _ -> sync_progress ctx; progress_percent () >= 100
        | None -> false);
      ti_action = (fun ctx -> ctx.show_info (summary ctx)) } ]

let handle_request (ctx : gui_context) (req : string) : string option =
  match req with
  | "reading_progress" | "reading_progress:summary" ->
      Some (summary ctx)
  | "reading_progress_percent" | "reading_progress:percent" ->
      sync_progress ctx;
      Some (string_of_int (progress_percent ()))
  | "reading_progress_visited" | "reading_progress:visited" ->
      Some (string_of_int (visited_count ()))
  | _ -> None
