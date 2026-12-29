(** 自动化回归测试：数据库 CRUD（书签/高亮/笔记/区域批注/图形标注/翻译历史）、
    笔记导入解析、翻译目标语言映射、PDF 文本层惰性读取。
    运行：./tools/run-tests.sh *)

let _ = Preload.touch ()
let failures = ref 0
let checks = ref 0

let check (name : string) (cond : bool) =
  incr checks;
  if not cond then begin
    incr failures;
    Printf.eprintf "FAIL: %s\n%!" name
  end

let eq_int name a b =
  check (Printf.sprintf "%s (got %d, expected %d)" name a b) (a = b)

let eq_str name a b =
  check (Printf.sprintf "%s (got %S, expected %S)" name a b) (a = b)

let eq_bool name a b = check (Printf.sprintf "%s (got %b)" name a) (a = b)

let contains_sub hay needle =
  let hl = String.length hay and nl = String.length needle in
  if nl = 0 then true
  else if nl > hl then false
  else
    let rec loop i =
      if i + nl > hl then false
      else if String.sub hay i nl = needle then true
      else loop (i + 1)
    in
    loop 0

let test_db () =
  let path =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "learnabook_test_core_%d.db" (Unix.getpid ()))
  in
  (try Sys.remove path with _ -> ());
  let db = Db.init path in
  let book : Plugin_intf.book_handle = {
    id = "book-test"; title = "Test Book"; author = "Tester";
    file_path = "/tmp/test-book.txt"; total_pages = 10;
  } in
  Db.upsert_book db book;
  Db.save_setting db "translate_target" "ja";
  check "setting saved" (Db.load_setting db "translate_target" = Some "ja");

  (* 高亮 CRUD 与颜色/样式修改 *)
  let hid =
    Db.add_highlight ~chapter_index:2 ~style:"underline"
      db "book-test" 3 10 20 "hello world" "#FFE066"
  in
  let hs = Db.get_highlights_for_book db "book-test" in
  eq_int "highlight count" (List.length hs) 1;
  (match hs with
   | [h] ->
       eq_int "highlight id" h.Db.h_id hid;
       eq_int "highlight chapter" h.Db.h_chapter_index 2;
       eq_str "highlight style" h.Db.h_style "underline";
       eq_str "highlight color" h.Db.h_color "#FFE066"
   | _ -> ());
  Db.update_highlight_color db hid "#A3D5FF";
  Db.update_highlight_style db hid "strikethrough";
  (match Db.get_highlights_for_book db "book-test" with
   | [h] ->
       eq_str "highlight color updated" h.Db.h_color "#A3D5FF";
       eq_str "highlight style updated" h.Db.h_style "strikethrough"
   | _ -> check "highlight updated single" false);
  Db.remove_highlight db hid;
  eq_int "highlight removed" (List.length (Db.get_highlights_for_book db "book-test")) 0;

  (* 笔记与固定版式区域批注 CRUD *)
  let nid = Db.add_note ~chapter_index:0 ~char_offset:4 ~char_end_offset:9
      db "book-test" 1 None "plain note" in
  let rid = Db.add_region_note db "book-test" 1 0 0.1 0.2 0.5 0.6 "#E53935" "" in
  let notes = Db.get_notes_for_book db "book-test" in
  eq_int "note count" (List.length notes) 2;
  check "plain note present"
    (List.exists (fun (n : Db.note) ->
         n.Db.n_id = nid && n.Db.n_content = "plain note") notes);
  check "region note present"
    (List.exists (fun (n : Db.note) ->
         n.Db.n_id = rid && n.Db.n_region_color = "#E53935"
         && abs_float (n.Db.n_region_x0 -. 0.1) < 1e-6) notes);
  Db.update_note_region db rid 0.2 0.3 0.7 0.8;
  Db.update_note_region_color db rid "#D0B3FF";
  (match List.find_opt (fun (n : Db.note) -> n.Db.n_id = rid)
           (Db.get_notes_for_book db "book-test") with
   | Some n ->
       check "region moved"
         (abs_float (n.Db.n_region_x0 -. 0.2) < 1e-6
          && abs_float (n.Db.n_region_y1 -. 0.8) < 1e-6);
       eq_str "region color updated" n.Db.n_region_color "#D0B3FF"
   | None -> check "region note found after update" false);
  Db.delete_note db rid;
  Db.delete_note db nid;
  eq_int "notes removed" (List.length (Db.get_notes_for_book db "book-test")) 0;

  (* 书签 CRUD *)
  Db.add_bookmark ~chapter_index:0 ~char_offset:42 db "book-test" 1 "start";
  let bms = Db.get_bookmarks_for_book db "book-test" in
  eq_int "bookmark count" (List.length bms) 1;
  (match bms with
   | [b] ->
       eq_int "bookmark page" b.Db.bm_page 1;
       eq_str "bookmark label" b.Db.bm_label "start";
       eq_int "bookmark char offset" b.Db.bm_char_offset 42;
       Db.delete_bookmark db b.Db.bm_id
   | _ -> ());
  eq_int "bookmark removed"
    (List.length (Db.get_bookmarks_for_book db "book-test")) 0;

  (* 图形标注 CRUD：手写/箭头/矩形/图章共用 annotations 表与 JSON 数据 *)
  let ink_data = {|{"points":[[0.1,0.2],[0.3,0.4]]}|} in
  let aid = Db.add_annotation db "book-test" 0 "ink" "#E53935" 0.004 ink_data in
  let anns = Db.get_annotations_for_book db "book-test" in
  eq_int "annotation count" (List.length anns) 1;
  (match anns with
   | [a] ->
       eq_int "annotation id" a.Db.an_id aid;
       eq_str "annotation kind" a.Db.an_kind "ink";
       eq_str "annotation data" a.Db.an_data ink_data;
       check "annotation width" (abs_float (a.Db.an_width -. 0.004) < 1e-9)
   | _ -> ());
  let moved = {|{"points":[[0.2,0.3],[0.4,0.5]]}|} in
  Db.update_annotation_data db aid moved;
  Db.update_annotation_color db aid "#A8E6A3";
  (match Db.get_annotations_for_book db "book-test" with
   | [a] ->
       eq_str "annotation data updated" a.Db.an_data moved;
       eq_str "annotation color updated" a.Db.an_color "#A8E6A3"
   | _ -> check "annotation updated single" false);
  let sid =
    Db.add_annotation db "book-test" 1 "stamp" "#E53935" 0.0035
      {|{"x":0.5,"y":0.5,"text":"重要","size":0.075}|}
  in
  check "annotation page filter"
    (List.length (Db.get_annotations_for_book db "book-test") = 2);
  Db.delete_annotation db aid;
  Db.delete_annotation db sid;
  eq_int "annotations removed"
    (List.length (Db.get_annotations_for_book db "book-test")) 0;

  (* 翻译历史 CRUD：新记录在前、删除与清空 *)
  ignore (Db.add_translation_history db ~book_id:"book-test"
            ~source_text:"hello" ~translated_text:"你好"
            ~detected_lang:"en" ~target_lang:"zh-CN"
            ~provider:"Google Translate" ());
  ignore (Db.add_translation_history db ~book_id:"book-test"
            ~source_text:"world" ~translated_text:"世界"
            ~detected_lang:"en" ~target_lang:"zh-CN"
            ~provider:"Google Translate" ());
  let hist = Db.get_translation_history db ~limit:10 () in
  eq_int "translation history count" (List.length hist) 2;
  (match hist with
   | first :: _ -> eq_str "translation history newest first"
                     first.Db.th_source_text "world"
   | [] -> check "translation history nonempty" false);
  (match hist with
   | _ :: second :: _ ->
       Db.delete_translation_history db second.Db.th_id
   | _ -> ());
  eq_int "translation history deleted"
    (List.length (Db.get_translation_history db ())) 1;
  Db.clear_translation_history db;
  eq_int "translation history cleared"
    (List.length (Db.get_translation_history db ())) 0;

  (try Sys.remove path with _ -> ());
  (try Sys.remove (path ^ "-wal") with _ -> ());
  (try Sys.remove (path ^ "-shm") with _ -> ())

let test_translate () =
  Locale.load_from_dir (Filename.concat (Sys.getcwd ()) "assets/i18n");
  Locale.set_lang "en";
  eq_str "translate en label ko" (Translate.language_label "ko") "Korean";
  Locale.set_lang "zh-CN";
  eq_str "translate zh label ko" (Translate.language_label "ko") "韩语";
  Locale.set_lang "en";

  check "normalize zh" (Translate.normalize_target_code_input "zh" = Some "zh-CN");
  check "normalize zh-TW alias"
    (Translate.normalize_target_code_input "zh-Hant" = Some "zh-TW");
  check "normalize pt-BR" (Translate.normalize_target_code_input "PT-BR" = Some "pt");
  check "normalize auto" (Translate.normalize_target_code_input " auto " = Some "auto");
  check "normalize custom code"
    (Translate.normalize_target_code_input "tlh" = Some "tlh");
  check "normalize invalid code"
    (Translate.normalize_target_code_input "1bad!" = None);
  check "supported th" (Translate.is_supported_target "th");
  check "supported custom" (Translate.is_supported_target "xx-YY");
  check "unsupported invalid" (not (Translate.is_supported_target "?"));

  check "deepl zh-CN"
    (Translate.deepl_target_lang "zh-CN" = Some "ZH-HANS");
  check "deepl en" (Translate.deepl_target_lang "en" = Some "EN-US");
  check "deepl unsupported vi" (Translate.deepl_target_lang "vi" = None);
  check "deepl custom code"
    (Translate.deepl_target_lang "xx" = Some "XX");
  eq_str "openai ko" (Translate.openai_language_name "ko") "Korean";
  eq_str "openai zh-TW" (Translate.openai_language_name "zh-TW")
    "Traditional Chinese";
  eq_str "openai custom" (Translate.openai_language_name "tlh") "tlh";

  let cfg provider api_key base_url model : Translate.provider_config =
    { Translate.provider; api_key; base_url; model }
  in
  check "google config ok"
    (Translate.config_error (cfg "google" "" "" "") = None);
  check "deepl key required"
    (Translate.config_error (cfg "deepl" "" "" "") <> None);
  check "deepl key ok"
    (Translate.config_error (cfg "deepl" "abc:fx" "" "") = None);
  check "openai base required"
    (Translate.config_error (cfg "openai" "k" "ftp://x" "m") <> None);
  check "openai key required"
    (Translate.config_error (cfg "openai" "" "https://api.openai.com/v1" "m") <> None);
  check "openai config ok"
    (Translate.config_error (cfg "openai" "k" "https://api.openai.com/v1" "m") = None);

  let (cut, trunc) = Translate.truncate_chars ~max_chars:3 "abcdef" in
  eq_str "truncate text" cut "abc";
  eq_bool "truncate flag" trunc true;
  let (cut2, trunc2) = Translate.truncate_chars ~max_chars:3 "abc" in
  eq_str "no truncate text" cut2 "abc";
  eq_bool "no truncate flag" trunc2 false

let test_notes_import () =
  let md =
    "## 高亮 - 第 1 页\n\
     > hello world\n\
     <!-- lab-anchor kind=highlight page=1 ch=0 s=0 e=11 color=#a3d5ff style=strikethrough -->\n\
     ## 笔记 - 第 2 页\n\
     > quoted\n\
     <!-- lab-anchor kind=note page=2 ch=1 s=5 e=10 color=#FFE066 style=highlight -->\n\
     note body\n\
     ## 区域批注 - 第 3 页\n\
     <!-- lab-anchor kind=note page=3 ch=2 s=0 e=0 color=#D0B3FF region=0.1,0.2,0.4,0.6 -->\n\
     region body\n"
  in
  let entries = Notes_import.parse_markdown md in
  eq_int "import entry count" (List.length entries) 3;
  (match entries with
   | e1 :: e2 :: e3 :: _ ->
       check "highlight kind" (e1.Notes_import.e_kind = Notes_import.Highlight);
       eq_str "highlight color normalized" e1.Notes_import.e_color "#A3D5FF";
       eq_str "highlight style" e1.Notes_import.e_style "strikethrough";
       eq_str "highlight quote" e1.Notes_import.e_quote "hello world";
       check "highlight anchor offsets"
         (match e1.Notes_import.e_anchor with
          | Some a ->
              a.Notes_import.a_ch = Some 0
              && a.Notes_import.a_s = Some 0
              && a.Notes_import.a_e = Some 11
          | None -> false);
       check "note kind" (e2.Notes_import.e_kind = Notes_import.Note);
       eq_str "note content" e2.Notes_import.e_content "note body";
       check "region anchor parsed"
         (match e3.Notes_import.e_anchor with
          | Some a ->
              (match a.Notes_import.a_region with
               | Some (x0, _y0, _x1, y1) ->
                   abs_float (x0 -. 0.1) < 1e-6
                   && abs_float (y1 -. 0.6) < 1e-6
               | None -> false)
          | None -> false);
       eq_str "region color" e3.Notes_import.e_color "#D0B3FF"
   | _ -> check "import entries shape" false)

let test_pdf_lazy_text () =
  let path =
    Filename.concat (Filename.concat (Sys.getcwd ()) "tests/fixtures")
      "test12.pdf"
  in
  match Pdf_format.open_document path with
  | Error msg ->
      check ("open fixture pdf: " ^ msg) false
  | Ok fd ->
      eq_int "pdf page count" (Array.length fd.Book_format.fd_pages) 12;
      (* 打开时不应抽取文本层：PDF 页面文本保持为空，通过 fd_page_text 惰性读取 *)
      eq_str "pdf page text lazy at open" fd.fd_pages.(0).fp_text "";
      check "pdf has lazy page_text callback" (fd.fd_page_text <> None);
      (match fd.fd_page_text with
       | Some fn ->
           (match fn ~page:0 with
            | Ok text ->
                check "lazy page text nonempty" (String.length text > 0);
                check "lazy page text content" (contains_sub text "Test Page")
            | Error msg -> check ("lazy page text error: " ^ msg) false)
       | None -> ());
      (match fd.fd_page_layout with
       | Some fn ->
           (match fn ~page:0 with
            | Ok layout ->
                check "page layout boxes nonempty"
                  (Array.length layout.Book_format.ftl_boxes > 0)
            | Error msg -> check ("page layout error: " ^ msg) false)
       | None -> check "pdf layout callback present" false);
      (try fd.fd_close () with _ -> ())

let test_pdf_export () =
  let font = Filename.concat (Sys.getcwd ()) "assets/fonts/LXGWWenKai-Regular.ttf" in
  check "export font exists" (Sys.file_exists font);
  let entries : Pdf_export.entry list = [
    { Pdf_export.page_label = "Page 1"; kind_label = "Highlight";
      quote = "Hello world"; note = ""; color = Some (255, 224, 102);
      region = None; region_detail = "" };
    { Pdf_export.page_label = "Page 1"; kind_label = "Note";
      quote = "A quote"; note = "Some note body"; color = Some (163, 213, 255);
      region = None; region_detail = "" };
    { Pdf_export.page_label = "Page 2"; kind_label = "Region";
      quote = ""; note = "Region note"; color = Some (208, 179, 255);
      region = Some (0.1, 0.2, 0.4, 0.6, (208, 179, 255));
      region_detail = "0.100, 0.200 - 0.400, 0.600 · #D0B3FF" };
  ] in
  (match Pdf_export.render_notes_pdf ~font_path:font
           ~title:"Test Book" ~author:"Tester" ~exported:"2026-01-01"
           ~empty_text:"empty" entries with
   | Ok pdf ->
       check "export pdf starts with header"
         (String.length pdf > 100 && String.sub pdf 0 8 = "%PDF-1.4");
       check "export pdf has page object" (contains_sub pdf "/Type /Page")
   | Error msg -> check ("export pdf failed: " ^ msg) false)

module Gui_plugin_test_a = struct
  include Gui_plugin_intf.Defaults
  let name = "GuiPluginTestA"
  let version = "1.0.0"
  let description = "GUI plugin registry test A"
  let description_key = Some "test.gui.desc"
  let loads = ref 0
  let unloads = ref 0
  let book_opens = ref 0
  let book_closes = ref 0
  let app_closes = ref 0
  let last_page = ref 0
  let last_theme : Gui_plugin_intf.theme_mode option ref = ref None
  let last_lang : Locale.lang option ref = ref None
  let last_selection : (string * (int * int) option) option ref = ref None
  let menu_action = ref 0
  let toolbar_action = ref 0
  let on_gui_load (_ctx : Gui_plugin_intf.gui_context) = incr loads
  let on_gui_unload () = incr unloads
  let on_book_open (_ctx : Gui_plugin_intf.gui_context)
      (_book : Plugin_intf.book_handle) = incr book_opens
  let on_book_close (_ctx : Gui_plugin_intf.gui_context) = incr book_closes
  let on_page_change (_ctx : Gui_plugin_intf.gui_context) p = last_page := p
  let on_theme_change (_ctx : Gui_plugin_intf.gui_context) t = last_theme := Some t
  let on_language_change (_ctx : Gui_plugin_intf.gui_context) l = last_lang := Some l
  let on_selection (_ctx : Gui_plugin_intf.gui_context) text range =
    last_selection := Some (text, range)
  let on_app_close (_ctx : Gui_plugin_intf.gui_context) = incr app_closes
  let menu_items (_ctx : Gui_plugin_intf.gui_context) =
    [ { Gui_plugin_intf.mi_id = "b"; mi_label = "B";
        mi_section = Gui_plugin_intf.Menu_tools; mi_order = 20;
        mi_enabled = Some (fun _ -> true);
        mi_action = (fun _ -> incr menu_action) };
      { Gui_plugin_intf.mi_id = "a"; mi_label = "A";
        mi_section = Gui_plugin_intf.Menu_tools; mi_order = 10;
        mi_enabled = None;
        mi_action = (fun _ -> incr menu_action) };
      { Gui_plugin_intf.mi_id = "hidden"; mi_label = "Hidden";
        mi_section = Gui_plugin_intf.Menu_tools; mi_order = 1;
        mi_enabled = Some (fun _ -> false);
        mi_action = (fun _ -> incr menu_action) };
    ]
  let toolbar_items (_ctx : Gui_plugin_intf.gui_context) =
    [ { Gui_plugin_intf.ti_id = "t1"; ti_label = "Tool";
        ti_order = 5; ti_visible = Some (fun _ -> true);
        ti_active = Some (fun _ -> true);
        ti_action = (fun _ -> incr toolbar_action) } ]
  let sidebar_widget (_ctx : Gui_plugin_intf.gui_context) =
    Some (Bogue.Layout.resident ~w:80 ~h:20 (Bogue.Widget.label "Sidebar"))
  let right_sidebar_tabs (_ctx : Gui_plugin_intf.gui_context) =
    [ { Gui_plugin_intf.rst_id = "test-tab";
        rst_title = "Test Tab";
        rst_build = (fun () ->
          Bogue.Layout.resident ~w:80 ~h:20
            (Bogue.Widget.label "RightSidebar")) } ]
  let shortcut_action = ref 0
  let shortcuts (_ctx : Gui_plugin_intf.gui_context) =
    [ { Gui_plugin_intf.si_id = "test-shortcut";
        si_key = Tsdl.Sdl.K.g;
        si_ctrl = true;
        si_shift = false;
        si_visible = Some (fun _ -> true);
        si_enabled = Some (fun _ -> true);
        si_action = (fun _ -> incr shortcut_action) } ]
  let handle_request (_ctx : Gui_plugin_intf.gui_context) req =
    if req = "ping" then Some "pong-a" else None
end

module Gui_plugin_test_b = struct
  include Gui_plugin_intf.Defaults
  let name = "GuiPluginTestB"
  let version = "1.0.0"
  let description = "GUI plugin registry test B"
  let menu_items (_ctx : Gui_plugin_intf.gui_context) =
    [ { Gui_plugin_intf.mi_id = "s1"; mi_label = "Setting";
        mi_section = Gui_plugin_intf.Menu_settings; mi_order = 0;
        mi_enabled = None; mi_action = (fun _ -> ()) } ]
  let handle_request (_ctx : Gui_plugin_intf.gui_context) req =
    if req = "ping" then Some "pong-b" else None
end

let test_gui_plugin_registry () =
  let reg = Gui_plugin_registry.create () in
  let kernel = Kernel.create () in
  let ctx : Gui_plugin_intf.gui_context = {
    kernel;
    db = None;
    current_book = (fun () -> None);
    current_page = (fun () -> 1);
    total_pages = (fun () -> 1);
    is_fixed_layout = (fun () -> false);
    is_pdf = (fun () -> false);
    theme = (fun () -> `Light);
    language = (fun () -> "en");
    current_selection = (fun () -> ("", None));
    show_info = (fun _ -> ());
    show_modal = (fun ?on_close:_ _ -> ());
    close_modal = (fun () -> ());
    request_reader = (fun _ -> "");
    go_to_page = (fun _ -> ());
    refresh_ui = (fun () -> ());
    open_book_in_new_tab = (fun _ -> ());
    load_setting = (fun _ -> None);
    save_setting = (fun _ _ -> ());
  } in
  Gui_plugin_registry.register reg (module Gui_plugin_test_a);
  Gui_plugin_registry.register reg (module Gui_plugin_test_b);
  eq_int "gui plugins registered" (List.length (Gui_plugin_registry.list_plugins reg)) 2;
  Gui_plugin_registry.init reg ctx;
  eq_int "gui plugin load hook" !Gui_plugin_test_a.loads 1;
  let menu = Gui_plugin_registry.resolved_menu_items reg in
  let labels = List.map (fun (r : Gui_plugin_registry.resolved_menu_item) ->
      r.Gui_plugin_registry.rmi_label) menu in
  check "gui menu sorted and disabled filtered"
    (labels = ["Setting"; "A"; "B"]);
  (match List.find_opt (fun (r : Gui_plugin_registry.resolved_menu_item) ->
       r.Gui_plugin_registry.rmi_label = "A") menu with
   | Some item -> item.Gui_plugin_registry.rmi_action ()
   | None -> ());
  eq_int "gui menu action" !Gui_plugin_test_a.menu_action 1;
  let tools = List.filter (fun (r : Gui_plugin_registry.resolved_menu_item) ->
      r.Gui_plugin_registry.rmi_section = Gui_plugin_intf.Menu_tools) menu in
  eq_int "gui tools menu count" (List.length tools) 2;
  let toolbar = Gui_plugin_registry.resolved_toolbar_items reg in
  eq_int "gui toolbar count" (List.length toolbar) 1;
  let detailed = Gui_plugin_registry.list_plugins_detailed reg in
  (match detailed with
   | (_, _, _, _, desc_key, core, _) :: _ ->
       check "gui plugin description key" (desc_key = Some "test.gui.desc");
       check "gui plugin core flag" (not core)
   | [] -> check "gui plugin detailed nonempty" false);
  Locale.set_lang "en";
  check "locale has_key true" (Locale.has_key "menu.open");
  check "locale has_key false" (not (Locale.has_key "no.such.key.xyz"));
  eq_int "gui sidebar widget count"
    (List.length (Gui_plugin_registry.resolved_sidebar_widgets reg)) 1;
  eq_int "gui right sidebar tab count"
    (List.length (Gui_plugin_registry.resolved_right_sidebar_tabs reg)) 1;
  let sc_list = Gui_plugin_registry.resolved_shortcuts reg in
  eq_int "gui shortcut count" (List.length sc_list) 1;
  (match sc_list with
   | sc :: _ ->
       check "gui shortcut key" (sc.Gui_plugin_registry.rsi_key = Tsdl.Sdl.K.g);
       check "gui shortcut ctrl" sc.Gui_plugin_registry.rsi_ctrl;
       sc.Gui_plugin_registry.rsi_action ();
       eq_int "gui shortcut action" !Gui_plugin_test_a.shortcut_action 1
   | [] -> check "gui shortcut single item" false);
  (match toolbar with
   | ti :: _ ->
       check "gui toolbar active" ti.Gui_plugin_registry.rti_active;
       ti.Gui_plugin_registry.rti_action ()
   | [] -> ());
  eq_int "gui toolbar action" !Gui_plugin_test_a.toolbar_action 1;
  Gui_plugin_registry.dispatch_page_change reg 7;
  eq_int "gui page hook" !Gui_plugin_test_a.last_page 7;
  Gui_plugin_registry.dispatch_theme_change reg `Dark;
  check "gui theme hook" (!Gui_plugin_test_a.last_theme = Some `Dark);
  Gui_plugin_registry.dispatch_language_change reg "zh-CN";
  check "gui language hook" (!Gui_plugin_test_a.last_lang = Some "zh-CN");
  Gui_plugin_registry.dispatch_selection reg "hello" (Some (2, 5));
  check "gui selection hook"
    (!Gui_plugin_test_a.last_selection = Some ("hello", Some (2, 5)));
  let book : Plugin_intf.book_handle = {
    id = "b1"; title = "Book"; author = "Author";
    file_path = "/tmp/b1.epub"; total_pages = 10;
  } in
  Gui_plugin_registry.dispatch_book_open reg book;
  eq_int "gui book open hook" !Gui_plugin_test_a.book_opens 1;
  Gui_plugin_registry.dispatch_book_close reg;
  eq_int "gui book close hook" !Gui_plugin_test_a.book_closes 1;
  check "gui plugin request first wins"
    (Gui_plugin_registry.request reg "ping" = Some "pong-a");
  check "gui plugin request none" (Gui_plugin_registry.request reg "nope" = None);
  Gui_plugin_registry.set_enabled reg "GuiPluginTestA" false;
  eq_int "gui plugin disable unload" !Gui_plugin_test_a.unloads 1;
  eq_int "gui menu without disabled plugin"
    (List.length (Gui_plugin_registry.resolved_menu_items reg)) 1;
  eq_int "gui sidebar without disabled plugin"
    (List.length (Gui_plugin_registry.resolved_sidebar_widgets reg)) 0;
  eq_int "gui right sidebar without disabled plugin"
    (List.length (Gui_plugin_registry.resolved_right_sidebar_tabs reg)) 0;
  let sc_disabled = Gui_plugin_registry.resolved_shortcuts reg in
  eq_int "gui shortcuts remain registered for dynamic enable"
    (List.length sc_disabled) 1;
  (match sc_disabled with
   | sc :: _ ->
       let before = !Gui_plugin_test_a.shortcut_action in
       sc.Gui_plugin_registry.rsi_action ();
       eq_int "gui disabled plugin shortcut is no-op"
         !Gui_plugin_test_a.shortcut_action before
   | [] -> ());
  check "gui request skips disabled plugin"
    (Gui_plugin_registry.request reg "ping" = Some "pong-b");
  Gui_plugin_registry.set_enabled reg "GuiPluginTestA" true;
  eq_int "gui plugin re-enable load" !Gui_plugin_test_a.loads 2;
  eq_int "gui sidebar re-enabled"
    (List.length (Gui_plugin_registry.resolved_sidebar_widgets reg)) 1;
  eq_int "gui right sidebar re-enabled"
    (List.length (Gui_plugin_registry.resolved_right_sidebar_tabs reg)) 1;
  (match Gui_plugin_registry.resolved_shortcuts reg with
   | sc :: _ ->
       sc.Gui_plugin_registry.rsi_action ();
       eq_int "gui shortcut works after re-enable"
         !Gui_plugin_test_a.shortcut_action 2
   | [] -> check "gui shortcut re-enabled list" false);
  Gui_plugin_registry.shutdown reg;
  eq_int "gui plugin app close hook" !Gui_plugin_test_a.app_closes 1;
  eq_int "gui plugin shutdown unload" !Gui_plugin_test_a.unloads 2

module Kernel_core_test_plugin = struct
  let name = "KernelCoreTest"
  let version = "1.0.0"
  let description = "Kernel core service test"
  let name_key = None
  let description_key = None
  let on_load (_ctx : Plugin_intf.context) = ()
  let on_unload () = ()
  let on_book_open (_b : Plugin_intf.book_handle) = ()
  let on_page_change (_p : Plugin_intf.page_number) = ()
  let on_text_select (_t : string) (_s : int) (_e : int) = ()
  let on_app_close () = ()
  let sidebar_widget (_ctx : Plugin_intf.context) : Bogue.Layout.t option = None
  let toolbar_buttons () : (string * (unit -> unit)) list = []
  let menu_items () : (string * (unit -> unit)) list = []
  let handle_request (req : string) : string option =
    if req = "ping" then Some "core-pong" else None
end

module Kernel_contrib_test_plugin = struct
  let name = "KernelContribTest"
  let version = "1.0.0"
  let description = "Kernel plugin UI contribution test"
  let name_key = None
  let description_key = None
  let unloads = ref 0
  let on_load (_ctx : Plugin_intf.context) = ()
  let on_unload () = incr unloads
  let on_book_open (_b : Plugin_intf.book_handle) = ()
  let on_page_change (_p : Plugin_intf.page_number) = ()
  let on_text_select (_t : string) (_s : int) (_e : int) = ()
  let on_app_close () = ()
  let sidebar_widget (_ctx : Plugin_intf.context) : Bogue.Layout.t option =
    Some (Bogue.Layout.resident ~w:80 ~h:20 (Bogue.Widget.label "KernelSide"))
  let toolbar_buttons () : (string * (unit -> unit)) list =
    [ ("Test Toolbar", fun () -> ()) ]
  let menu_items () : (string * (unit -> unit)) list =
    [ ("Test Menu", fun () -> ()) ]
  let handle_request (_req : string) : string option = None
end

module Format_test_text = struct
  let name = "tfmt"
  let version = "1.2.3"
  let description = "Test text format"
  let extensions = [".tfmt"]
  let parse (_path : string) : (Book_format.document, string) result =
    Ok { Book_format.title = "T"; author = "A"; chapters = [];
         total_chars = 0; cover_image = None }
end

module Format_test_fixed = struct
  let name = "tfix"
  let version = "2.0.0"
  let description = "Test fixed format"
  let extensions = [".tfix"]
  let open_document ?password:_ (_path : string)
      : (Book_format.fixed_document, string) result =
    Ok { Book_format.fd_title = "F"; fd_author = "A";
         fd_pages = [||]; fd_outline = [];
         fd_render_page = (fun ~page:_ ~max_width:_ ~max_height:_ -> Error "none");
         fd_render_page_theme = None;
         fd_close = (fun () -> ());
         fd_page_layout = None;
         fd_page_links = None;
         fd_page_text = None }
  let probe_open ?password:_ (_path : string) : (unit, string) result = Ok ()
end

let test_format_plugin_framework () =
  let k = Kernel.create () in
  let saved = Hashtbl.create 4 in
  let save_setting key value = Hashtbl.replace saved key value in
  check "format text unsupported before register"
    (not (Book_format.looks_like_supported "a.tfmt"));
  check "format fixed unsupported before register"
    (not (Book_format.looks_like_supported "a.tfix"));
  Kernel.register k (module Format_plugin.Make_text (Format_test_text));
  Kernel.register k (module Format_plugin.Make_fixed (Format_test_fixed));
  check "format text supported after register"
    (Book_format.looks_like_supported "a.tfmt");
  check "format fixed supported after register"
    (Book_format.looks_like_supported "a.tfix");
  check "format parse_file_any text ok"
    (match Book_format.parse_file_any "a.tfmt" with
     | Ok (Book_format.Reflow_document doc) -> doc.Book_format.title = "T"
     | _ -> false);
  check "format parse_file_any fixed ok"
    (match Book_format.parse_file_any "a.tfix" with
     | Ok (Book_format.Fixed_document fd) -> fd.Book_format.fd_title = "F"
     | _ -> false);
  let detailed = Kernel.list_plugins_detailed k in
  (match List.find_opt (fun (name, _, _, _, _, _) -> name = "TFMT") detailed with
   | Some (_, version, _, name_key, desc_key, enabled) ->
       eq_str "format plugin version" version "1.2.3";
       check "format plugin no name key" (name_key = None);
       check "format plugin description key"
         (desc_key = Some "plugin.format.text.desc");
       check "format plugin starts enabled" enabled
   | None -> check "format plugin detailed entry" false);
  (match List.find_opt (fun (name, _, _, _, _, _) -> name = "TFIX") detailed with
   | Some (_, _, _, _, desc_key, _) ->
       check "fixed format plugin description key"
         (desc_key = Some "plugin.format.fixed.desc")
   | None -> check "fixed format plugin detailed entry" false);
  check "format request extensions"
    (Kernel.request k "TFMT" "extensions" = Some ".tfmt");
  check "format request kind"
    (Kernel.request k "TFMT" "kind" = Some "text");
  check "fixed format request kind"
    (Kernel.request k "TFIX" "kind" = Some "fixed");
  check "format list_formats text"
    (List.exists (fun (f : Book_format.format_info) ->
         f.Book_format.f_name = "tfmt"
         && f.Book_format.f_kind = Book_format.Text_format)
       (Book_format.list_formats ()));
  check "format list_formats fixed"
    (List.exists (fun (f : Book_format.format_info) ->
         f.Book_format.f_name = "tfix"
         && f.Book_format.f_kind = Book_format.Fixed_format)
       (Book_format.list_formats ()));
  Kernel.set_enabled_persistent k ~save_setting "TFMT" false;
  check "format disable persisted"
    (Hashtbl.find_opt saved "plugin.kernel.TFMT" = Some "0");
  check "format disabled unsupported"
    (not (Book_format.looks_like_supported "a.tfmt"));
  check "format disabled parse fails"
    (match Book_format.parse_file_any "a.tfmt" with Error _ -> true | Ok _ -> false);
  check "format disabled listed as disabled"
    (match List.find_opt (fun (name, _, _, _, _, _) -> name = "TFMT")
             (Kernel.list_plugins_detailed k) with
     | Some (_, _, _, _, _, enabled) -> not enabled
     | None -> false);
  check "format fixed unaffected by text disable"
    (Book_format.looks_like_supported "a.tfix");
  Kernel.set_enabled k "TFMT" true;
  check "format re-enabled supported"
    (Book_format.looks_like_supported "a.tfmt");
  (* load_enabled_states 从启用变为禁用时必须调用 on_unload 注销解析器 *)
  let k2 = Kernel.create () in
  Kernel.register k2 (module Format_plugin.Make_text (Format_test_text));
  check "format k2 active before states"
    (Book_format.looks_like_supported "a.tfmt");
  Kernel.load_enabled_states k2
    ~get_setting:(fun key ->
      if key = "plugin.kernel.TFMT" then Some "0" else None);
  check "format load states unregisters disabled parser"
    (not (Book_format.looks_like_supported "a.tfmt"));
  check "format load states marks disabled"
    (not (Kernel.is_enabled k2 "TFMT"));
  Kernel.set_enabled k2 "TFMT" true;
  check "format re-enabled after load states"
    (Book_format.looks_like_supported "a.tfmt");
  Kernel.set_enabled k2 "TFMT" false;
  Kernel.set_enabled k "TFIX" false;
  check "format cleanup unregisters all"
    (not (Book_format.looks_like_supported "a.tfmt")
     && not (Book_format.looks_like_supported "a.tfix"))

let test_kernel_plugin_ui_contributions () =
  let k = Kernel.create () in
  Kernel.register k (module Kernel_contrib_test_plugin);
  eq_int "kernel plugin menu collected"
    (List.length (Kernel.collect_menu_items k)) 1;
  eq_int "kernel plugin toolbar collected"
    (List.length (Kernel.collect_toolbar_buttons k)) 1;
  eq_int "kernel plugin sidebar collected"
    (List.length (Kernel.collect_sidebar_widgets k)) 1;
  let kplug_list = Kernel.list_plugins k in
  eq_int "kernel plugin list count" (List.length kplug_list) 1;
  (match kplug_list with
   | [ (name, ver, _, enabled) ] ->
       eq_str "kernel plugin list name" name "KernelContribTest";
       eq_str "kernel plugin list version" ver "1.0.0";
       check "kernel plugin list enabled" enabled
   | _ -> check "kernel plugin list tuple" false);
  Kernel.set_enabled k "KernelContribTest" false;
  eq_int "kernel plugin disable calls on_unload"
    !Kernel_contrib_test_plugin.unloads 1;
  eq_int "kernel plugin disabled menu hidden"
    (List.length (Kernel.collect_menu_items k)) 0;
  eq_int "kernel plugin disabled toolbar hidden"
    (List.length (Kernel.collect_toolbar_buttons k)) 0;
  eq_int "kernel plugin disabled sidebar hidden"
    (List.length (Kernel.collect_sidebar_widgets k)) 0;
  check "kernel plugin is_enabled false"
    (not (Kernel.is_enabled k "KernelContribTest"));
  Kernel.set_enabled k "KernelContribTest" true;
  check "kernel plugin is_enabled true"
    (Kernel.is_enabled k "KernelContribTest");
  let old_kernel_ref = !Runtime_state.kernel_ref in
  Runtime_state.kernel_ref := Some k;
  check "runtime plugin_enabled true"
    (Runtime_state.plugin_enabled "KernelContribTest");
  Kernel.set_enabled k "KernelContribTest" false;
  check "runtime plugin_enabled false"
    (not (Runtime_state.plugin_enabled "KernelContribTest"));
  Kernel.set_enabled k "KernelContribTest" true;
  Runtime_state.kernel_ref := old_kernel_ref;
  Kernel.register_core k (module Kernel_core_test_plugin);
  check "kernel core service registered" (Kernel.is_core k "KernelCoreTest");
  check "kernel core service enabled" (Kernel.is_enabled k "KernelCoreTest");
  check "kernel core excluded from plugin list"
    (List.for_all (fun (name, _, _, _) -> name <> "KernelCoreTest")
       (Kernel.list_plugins k));
  check "kernel core listed as service"
    (List.exists (fun (name, _, _) -> name = "KernelCoreTest")
       (Kernel.list_core_services k));
  Kernel.set_enabled k "KernelCoreTest" false;
  check "kernel core cannot be disabled" (Kernel.is_enabled k "KernelCoreTest");
  eq_int "kernel core has no plugin UI"
    (List.length (Kernel.collect_sidebar_widgets k)) 1;
  check "kernel core request routed"
    (Kernel.request k "KernelCoreTest" "ping" = Some "core-pong");
  eq_int "kernel plugin re-enabled menu"
    (List.length (Kernel.collect_menu_items k)) 1;
  let hook_md = ref 0 and hook_pdf = ref 0 and hook_info = ref "" in
  Plugin_ui_hooks.export_notes_markdown_ref := (fun () -> incr hook_md);
  Plugin_ui_hooks.export_notes_pdf_ref := (fun () -> incr hook_pdf);
  Plugin_ui_hooks.show_info_ref := (fun msg -> hook_info := msg);
  Plugin_ui_hooks.export_notes_markdown ();
  Plugin_ui_hooks.export_notes_pdf ();
  Plugin_ui_hooks.show_info "hello plugin";
  Plugin_ui_hooks.translate_ref := (fun k -> "T:" ^ k);
  eq_int "plugin ui hook export md" !hook_md 1;
  eq_int "plugin ui hook export pdf" !hook_pdf 1;
  eq_str "plugin ui hook show info" !hook_info "hello plugin";
  eq_str "plugin ui hook tr" (Plugin_ui_hooks.tr "hello.key") "T:hello.key"

let i18n_format_specs (s : string) : string list =
  let n = String.length s in
  let rec loop i acc =
    if i >= n then List.rev acc
    else if s.[i] = '%' then
      if i + 1 < n && s.[i + 1] = '%' then loop (i + 2) acc
      else if i + 1 < n
              && (match s.[i + 1] with
                  | 'd' | 's' | 'i' | 'f' | 'x' | 'X' | 'u' | 'c' | 'g' -> true
                  | _ -> false)
      then loop (i + 2) (String.sub s i 2 :: acc)
      else loop (i + 1) acc
    else loop (i + 1) acc
  in
  loop 0 []

let i18n_newline_count (s : string) : int =
  String.fold_left (fun acc c -> if c = '\n' then acc + 1 else acc) 0 s

let test_locale_languages () =
  let dir = Filename.concat (Sys.getcwd ()) "assets/i18n" in
  Locale.load_from_dir dir;
  let en_keys =
    match Yojson.Basic.from_file (Filename.concat dir "en.json") with
    | `Assoc pairs -> List.map fst pairs
    | _ -> []
  in
  let codes =
    List.map (fun (l : Translate.language_option) -> l.Translate.lo_code)
      Translate.language_registry
  in
  eq_int "locale language registry count" (List.length codes) 48;
  check "locale native names cover registry"
    (List.for_all (fun code -> List.mem_assoc code Locale.native_names) codes);
  check "locale en keys count" (List.length en_keys > 300);
  let en_values =
    match Yojson.Basic.from_file (Filename.concat dir "en.json") with
    | `Assoc pairs ->
        List.filter_map (fun (k, v) ->
          match v with `String s -> Some (k, s) | _ -> None) pairs
    | _ -> []
  in
  let en_map = Hashtbl.create 512 in
  List.iter (fun (k, v) -> Hashtbl.replace en_map k v) en_values;
  List.iter (fun code ->
    let path = Filename.concat dir (code ^ ".json") in
    check ("locale file exists " ^ code) (Sys.file_exists path);
    let kv =
      try
        match Yojson.Basic.from_file path with
        | `Assoc pairs ->
            List.filter_map (fun (k, v) ->
              match v with `String s -> Some (k, s) | _ -> None) pairs
        | _ -> []
      with _ -> []
    in
    let keys = List.map fst kv in
    let missing = List.filter (fun k -> not (List.mem k keys)) en_keys in
    check (Printf.sprintf "locale keys complete %s (%d missing)" code (List.length missing))
      (missing = []);
    let format_ok = ref true and newline_ok = ref true and bullet_ok = ref true in
    List.iter (fun (k, v) ->
      match Hashtbl.find_opt en_map k with
      | None -> ()
      | Some ev ->
          if i18n_format_specs v <> i18n_format_specs ev then format_ok := false;
          if i18n_newline_count v <> i18n_newline_count ev then newline_ok := false;
          let ev_b = String.length ev >= 2 && String.sub ev 0 2 = "\226\128\162 " in
          let v_b = String.length v >= 2 && String.sub v 0 2 = "\226\128\162 " in
          let ev_bullet = String.length ev >= 4 && String.sub ev 0 4 = "\xe2\x80\xa2 " in
          let v_bullet = String.length v >= 4 && String.sub v 0 4 = "\xe2\x80\xa2 " in
          ignore ev_b; ignore v_b;
          if ev_bullet <> v_bullet then bullet_ok := false
    ) kv;
    check ("locale format placeholders " ^ code) !format_ok;
    check ("locale newlines " ^ code) !newline_ok;
    check ("locale bullets " ^ code) !bullet_ok;
    Locale.set_lang code;
    check ("locale load " ^ code)
      (Locale.tr "menu.open" <> "menu.open" && Locale.tr "menu.open" <> "");
    check ("locale chinese only zh " ^ code)
      (Locale.is_chinese () = (code = "zh-CN" || code = "zh-TW"))
  ) codes;
  Locale.set_lang "ar";
  let ar_menu = Locale.tr "menu.file" in
  check "locale rtl arabic shaped"
    (List.exists (fun cp ->
         (cp >= 0xFE70 && cp <= 0xFEFF) || (cp >= 0xFB50 && cp <= 0xFBFF))
       (Locale.rtl_utf8_decode ar_menu));
  let ar_status = Locale.tr "status.page" in
  check "locale rtl multi-placeholder template raw"
    (Locale.rtl_format_spec_count ar_status >= 2);
  check "locale hebrew reversed"
    (Locale.rtl_utf8_decode (Locale.display_text "שלום")
     = [0x05DD; 0x05D5; 0x05DC; 0x05E9]);
  check "locale arabic display contains presentation forms"
    (List.exists (fun cp -> cp >= 0xFE70 && cp <= 0xFEFF)
       (Locale.rtl_utf8_decode (Locale.display_text "العربية")));
  let ar_vis = Locale.rtl_visualize ~base_rtl:true "العربية PDF 5" in
  let mapped_vis, vis_map = Locale.rtl_visualize_with_map ~base_rtl:true "العربية PDF 5" in
  check "locale visual map matches text" (ar_vis = mapped_vis);
  check "locale visual map boundaries"
    (Array.length vis_map = String.length "العربية PDF 5" + 1
     && vis_map.(0) = String.length mapped_vis);
  Locale.set_lang "en";
  check "locale legacy zh alias" (Locale.lang_from_string "zh" = "zh-CN");
  check "locale zh-tw alias" (Locale.lang_from_string "zh_TW" = "zh-TW");
  check "locale native name ja" (Locale.native_language_name "ja" = "日本語");
  check "locale nb-NO maps to no"
    (match Translate.find_language "nb-NO" with
     | Some l -> l.Translate.lo_code = "no"
     | None -> false)

let test_builtin_gui_plugin () =
  Locale.set_lang "en";
  let reg = Gui_plugin_registry.create () in
  let kernel = Kernel.create () in
  let book_ref : Plugin_intf.book_handle option ref = ref None in
  let page_ref = ref 4 in
  let total_ref = ref 10 in
  let last_info = ref "" in
  let ctx : Gui_plugin_intf.gui_context = {
    kernel;
    db = None;
    current_book = (fun () -> !book_ref);
    current_page = (fun () -> !page_ref);
    total_pages = (fun () -> !total_ref);
    is_fixed_layout = (fun () -> false);
    is_pdf = (fun () -> false);
    theme = (fun () -> `Light);
    language = (fun () -> "en");
    current_selection = (fun () -> ("", None));
    show_info = (fun msg -> last_info := msg);
    show_modal = (fun ?on_close:_ _ -> ());
    close_modal = (fun () -> ());
    request_reader = (fun _ -> "");
    go_to_page = (fun _ -> ());
    refresh_ui = (fun () -> ());
    open_book_in_new_tab = (fun _ -> ());
    load_setting = (fun _ -> None);
    save_setting = (fun _ _ -> ());
  } in
  Gui_plugin_registry.register reg (module Reading_progress_plugin);
  Gui_plugin_registry.init reg ctx;
  let book : Plugin_intf.book_handle = {
    id = "progress-book"; title = "Progress Book"; author = "Tester";
    file_path = "/tmp/progress-book.epub"; total_pages = 10;
  } in
  book_ref := Some book;
  Gui_plugin_registry.dispatch_book_open reg book;
  eq_str "builtin plugin percent after open"
    (Option.value ~default:"" (Gui_plugin_registry.request reg "reading_progress:percent"))
    "40";
  eq_str "builtin plugin visited after open"
    (Option.value ~default:"" (Gui_plugin_registry.request reg "reading_progress:visited"))
    "1";
  page_ref := 5;
  Gui_plugin_registry.dispatch_page_change reg 5;
  eq_str "builtin plugin percent after page"
    (Option.value ~default:"" (Gui_plugin_registry.request reg "reading_progress:percent"))
    "50";
  eq_str "builtin plugin visited after page"
    (Option.value ~default:"" (Gui_plugin_registry.request reg "reading_progress:visited"))
    "2";
  let menu = Gui_plugin_registry.resolved_menu_items reg in
  eq_int "builtin plugin menu count" (List.length menu) 1;
  (match menu with
   | [item] ->
       check "builtin plugin menu in tools"
         (item.Gui_plugin_registry.rmi_section = Gui_plugin_intf.Menu_tools);
       check "builtin plugin menu label localized"
         (item.Gui_plugin_registry.rmi_label = "Progress...");
       item.Gui_plugin_registry.rmi_action ();
       check "builtin plugin menu info title" (contains_sub !last_info "Progress Book");
       check "builtin plugin menu info percent" (contains_sub !last_info "50%")
   | _ -> check "builtin plugin menu single item" false);
  let toolbar = Gui_plugin_registry.resolved_toolbar_items reg in
  eq_int "builtin plugin toolbar count" (List.length toolbar) 1;
  (match toolbar with
   | [ti] ->
       check "builtin plugin toolbar label localized"
         (ti.Gui_plugin_registry.rti_label = "Progress");
       check "builtin plugin toolbar inactive mid-book"
         (not ti.Gui_plugin_registry.rti_active);
       last_info := "";
       ti.Gui_plugin_registry.rti_action ();
       check "builtin plugin toolbar info" (contains_sub !last_info "Progress Book")
   | _ -> check "builtin plugin toolbar single item" false);
  Gui_plugin_registry.dispatch_theme_change reg `Dark;
  Gui_plugin_registry.dispatch_language_change reg "zh-CN";
  Gui_plugin_registry.dispatch_selection reg "你好" (Some (0, 6));
  page_ref := 10;
  Gui_plugin_registry.dispatch_page_change reg 10;
  eq_str "builtin plugin visited after extra page"
    (Option.value ~default:"" (Gui_plugin_registry.request reg "reading_progress:visited"))
    "3";
  let summary =
    Option.value ~default:"" (Gui_plugin_registry.request reg "reading_progress:summary")
  in
  check "builtin plugin summary percent" (contains_sub summary "100%");
  check "builtin plugin summary selection" (contains_sub summary "Selected characters: 2");
  check "builtin plugin summary theme" (contains_sub summary "Dark");
  check "builtin plugin summary language" (contains_sub summary "简体中文");
  let toolbar_end = Gui_plugin_registry.resolved_toolbar_items reg in
  (match toolbar_end with
   | [ti] ->
       check "builtin plugin toolbar active at 100%"
         ti.Gui_plugin_registry.rti_active
   | _ -> ());
  book_ref := None;
  page_ref := 1;
  total_ref := 0;
  Gui_plugin_registry.dispatch_book_close reg;
  eq_str "builtin plugin no book summary"
    (Option.value ~default:"" (Gui_plugin_registry.request reg "reading_progress:summary"))
    "No book is open.";
  eq_str "builtin plugin no book percent"
    (Option.value ~default:"" (Gui_plugin_registry.request reg "reading_progress:percent"))
    "0";
  check "builtin plugin unknown request"
    (Gui_plugin_registry.request reg "reading_progress:unknown" = None);
  Gui_plugin_registry.shutdown reg

let test_external_plugins () =
  let base =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "lab_ext_test_%d" (Unix.getpid ()))
  in
  let rec rm_rf p =
    if Sys.file_exists p then begin
      if Sys.is_directory p then begin
        Array.iter (fun n -> rm_rf (Filename.concat p n)) (Sys.readdir p);
        (try Unix.rmdir p with _ -> ())
      end else
        (try Sys.remove p with _ -> ())
    end
  in
  let rec mkdir_p p =
    if Sys.file_exists p then ()
    else begin
      mkdir_p (Filename.dirname p);
      (try Unix.mkdir p 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
    end
  in
  let write_file p s =
    let oc = open_out_bin p in
    output_string oc s;
    close_out oc
  in
  let wait_for pred timeout =
    let deadline = Unix.gettimeofday () +. timeout in
    let rec loop () =
      (try External_plugins.poll_once () with _ -> ());
      if pred () then true
      else if Unix.gettimeofday () >= deadline then false
      else begin Unix.sleepf 0.05; loop () end
    in
    loop ()
  in
  check "sha256 test vector abc"
    (Sha256.digest_string_hex "abc"
     = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad");
  check "sha256 test vector empty"
    (Sha256.digest_string_hex ""
     = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855");
  (* SHA-512 与 Ed25519 RFC 8032 测试向量 *)
  eq_str "sha512 test vector abc"
    (Sha512.digest_string_hex "abc")
    "ddaf35a193617abacc417349ae20413112e6fa4e89a97ea20a9eeee64b55d39a\
     2192992a274fc1a836ba3c23a3feebbd454d4423643ce80e2a9ac94fa54ca49f";
  let hex_bytes h =
    match Ed25519.string_of_hex h with
    | Some s -> s
    | None -> failwith ("invalid hex in test: " ^ h)
  in
  let seed1 =
    hex_bytes
      "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60"
  in
  let pk1 = Ed25519.public_key_of_seed seed1 in
  eq_str "ed25519 public key vector 1"
    (Ed25519.hex_of_string pk1)
    "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a";
  let sig1 = Ed25519.sign ~seed:seed1 ~msg:"" in
  eq_str "ed25519 signature vector 1"
    (Ed25519.hex_of_string sig1)
    "e5564300c360ac729086e2cc806e828a84877f1eb8e5d974d873e06522490155\
     5fb8821590a33bacc61e39701cf9b46bd25bf5f0595bbe24655141438e7a100b";
  check "ed25519 verify vector 1"
    (Ed25519.verify ~public_key:pk1 ~signature:sig1 ~msg:"");
  check "ed25519 verify rejects tampered message"
    (not (Ed25519.verify ~public_key:pk1 ~signature:sig1 ~msg:"x"));
  let seed2 =
    hex_bytes
      "4ccd089b28ff96da9db6c346ec114e0f5b8a319f35aba624da8cf6ed4fb8a6fb"
  in
  let pk2 = Ed25519.public_key_of_seed seed2 in
  eq_str "ed25519 public key vector 2"
    (Ed25519.hex_of_string pk2)
    "3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c";
  let sig2 = Ed25519.sign ~seed:seed2 ~msg:"\x72" in
  eq_str "ed25519 signature vector 2"
    (Ed25519.hex_of_string sig2)
    "92a009a9f0d4cab8720e820b5f642540a2b27b5416503f8fb3762223ebdb69da\
     085ac1e43e15996e458f3613d0f11d8c387b2eaeb4302aeeb00d291612bb0c00";
  check "ed25519 verify vector 2"
    (Ed25519.verify ~public_key:pk2 ~signature:sig2 ~msg:"\x72");
  check "ed25519 reject bad signature"
    (not (Ed25519.verify ~public_key:pk2 ~signature:sig1 ~msg:"\x72"));
  rm_rf base;
  let pdir = Filename.concat base "plugins/exttest" in
  mkdir_p pdir;
  let i18n_dir = Filename.concat pdir "i18n" in
  mkdir_p i18n_dir;
  write_file (Filename.concat i18n_dir "en.json")
    {ext|{"menu.title":"Test Menu I18n","panel.title":"Test Panel"}|ext};
  write_file (Filename.concat i18n_dir "zh-CN.json")
    {ext|{"menu.title":"测试菜单","panel.title":"测试面板"}|ext};
  let read_text path =
    let ic = open_in_bin path in
    Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
      really_input_string ic (in_channel_length ic))
  in
  let python_probe = Filename.concat base "python_exe.txt" in
  ignore (Sys.command
    (Printf.sprintf
       "python -c \"import sys; print(sys.executable)\" > \"%s\" 2>nul"
       python_probe));
  let python_exe =
    if Sys.file_exists python_probe then
      let s = String.trim (read_text python_probe) in
      if s = "" then "python" else s
    else "python"
  in
  let run_cmd prog args =
    let argv = Array.of_list (prog :: args) in
    let pid =
      Unix.create_process prog argv Unix.stdin Unix.stdout Unix.stderr
    in
    match snd (Unix.waitpid [] pid) with
    | Unix.WEXITED c -> c
    | _ -> -1
  in
  let manifest_json =
    Yojson.Basic.to_string
      (`Assoc [
        ("id", `String "exttest");
        ("name", `String "ExtTest");
        ("version", `String "1.0.0");
        ("description", `String "External test plugin");
        ("author", `String "Tester");
        ("api_version", `Int 1);
        ("runtime", `String "process");
        ("entrypoint", `String python_exe);
        ("args", `List [`String "${plugin_dir}/plugin.py"]);
        ("permissions", `List [
          `String "reader.selection"; `String "ui.menu";
          `String "ui.toolbar"; `String "ui.shortcut";
          `String "ui.selection_menu"; `String "ui.panel";
          `String "ui.dialog";]);
      ])
  in
  write_file (Filename.concat pdir "manifest.json") manifest_json;
  write_file (Filename.concat pdir "plugin.py")
    {ext|import sys, json
for line in sys.stdin:
    line = line.strip()
    if not line:
        continue
    try:
        msg = json.loads(line)
    except Exception:
        continue
    t = msg.get("type")
    if t == "init":
        out = {"type": "register",
               "menu_items": [{"id": "m1", "label": "Test Menu", "label_key": "menu.title", "section": "plugins", "order": 55}],
               "selection_items": [{"id": "s1", "label": "Test Selection", "order": 155}],
               "shortcuts": [{"id": "k1", "key": "F4", "ctrl": True, "shift": True}],
               "toolbar_items": [{"id": "t1", "label": "Test Toolbar", "order": 120}],
               "left_sidebar": {"id": "left", "title": "Test Left", "items": [{"kind": "text", "text": "Left text"}, {"kind": "button", "label": "Run", "action": "t1"}]},
               "right_sidebar_tabs": [{"id": "tab", "title": "Test Tab", "items": [{"kind": "text", "text": "Panel text"}]},
                 {"id": "rich", "title": "Rich", "items": [
                   {"kind": "progress", "label": "P", "percent": 40},
                   {"kind": "table", "columns": [{"label": "Name", "label_key": "col.name"}, {"label": "Value"}],
                    "rows": [[{"text": "A"}, "1"], ["B", 2]]},
                   {"kind": "image", "path": "assets/icon.png", "width": 64, "height": 32},
                   {"kind": "separator"}]}]}
        sys.stdout.write(json.dumps(out) + "\n")
        sys.stdout.flush()
    elif t == "invoke":
        sel = (msg.get("context") or {}).get("selection", {}) or {}
        out = {"type": "commands",
               "commands": [{"cmd": "notify",
                             "message": "INVOKED:" + str(msg.get("id")) + ":" + str(sel.get("text", ""))}]}
        sys.stdout.write(json.dumps(out) + "\n")
        sys.stdout.flush()
    elif t == "shutdown":
        break
|ext};
  (match
     External_plugins.parse_manifest
       (`Assoc [
          ("id", `String "bad");
          ("api_version", `Int 999);
          ("entrypoint", `String "x");
        ])
   with
   | Error msg ->
       check "external manifest rejects api_version" (contains_sub msg "api_version")
   | Ok _ -> check "external manifest rejects api_version" false);
  (match
     External_plugins.parse_manifest
       (`Assoc [
          ("id", `String "../evil");
          ("api_version", `Int 1);
          ("entrypoint", `String "x");
        ])
   with
   | Error _ -> check "external manifest rejects invalid id" true
   | Ok _ -> check "external manifest rejects invalid id" false);
  External_plugins.scan_plugins ~data_dir:base ~host_version:"1.2.0.0";
  External_plugins.load_enabled_states ~get_setting:(fun _ -> None);
  External_plugins.set_host_state ~language:"en" ~theme:"light";
  eq_str "external plugin i18n en"
    (External_plugins.plugin_tr "exttest" "menu.title" "fb") "Test Menu I18n";
  External_plugins.set_host_state ~language:"zh-CN" ~theme:"light";
  eq_str "external plugin i18n zh-CN"
    (External_plugins.plugin_tr "exttest" "menu.title" "fb") "测试菜单";
  External_plugins.set_host_state ~language:"en" ~theme:"light";
  let saved = ref [] in
  let save_setting k v = saved := (k, v) :: !saved in
  (match External_plugins.list_plugins () with
   | [p] ->
       eq_str "external plugin scanned id" p.External_plugins.s_id "exttest";
       eq_str "external plugin scanned name" p.External_plugins.s_name "ExtTest";
       check "external plugin disabled until permission consent"
         (not p.External_plugins.s_enabled && not p.External_plugins.s_consent_ok);
       eq_int "external plugin permissions parsed"
         (List.length p.External_plugins.s_permissions) 7;
       check "external plugin permissions query"
         (External_plugins.plugin_has_permission "exttest" "ui.menu"
          && not (External_plugins.plugin_has_permission "exttest" "network"));
       check "external plugin valid" p.External_plugins.s_valid
   | _ -> check "external plugin scanned list" false);
  External_plugins.set_enabled_persistent ~save_setting "exttest" true;
  check "external enable without consent stays disabled"
    (match External_plugins.list_plugins () with
     | [p] -> not p.External_plugins.s_enabled
     | _ -> false);
  check "external grant permissions"
    (External_plugins.grant_permissions ~save_setting "exttest");
  check "external consent persisted"
    (List.exists (fun (k, _) ->
         k = "plugin.external.exttest.consent") !saved);
  External_plugins.set_enabled_persistent ~save_setting "exttest" true;
  check "external enabled after consent"
    (match External_plugins.list_plugins () with
     | [p] -> p.External_plugins.s_enabled && p.External_plugins.s_consent_ok
     | _ -> false);
  let commands = ref [] in
  External_plugins.refresh_ui_ref := (fun () -> ());
  External_plugins.execute_commands_ref :=
    (fun id cmds -> commands := (id, cmds) :: !commands);
  External_plugins.set_host_state ~language:"en" ~theme:"light";
  External_plugins.start_enabled_plugins ();
  let registered () =
    match List.assoc_opt "exttest" (External_plugins.active_contributions ()) with
    | Some c -> c.External_plugins.menu <> []
    | None -> false
  in
  check "external plugin registers contributions" (wait_for registered 6.0);
  (match List.assoc_opt "exttest" (External_plugins.active_contributions ()) with
   | Some c ->
       check "external menu contribution registered"
         (List.exists (fun (m : External_plugins.menu_contribution) ->
              m.External_plugins.mc_id = "m1"
              && m.External_plugins.mc_label = "Test Menu"
              && m.External_plugins.mc_label_key = Some "menu.title")
            c.External_plugins.menu);
       check "external selection contribution registered"
         (List.exists (fun (s : External_plugins.selection_contribution) ->
              s.External_plugins.selc_id = "s1") c.External_plugins.selection);
       check "external shortcut contribution registered"
         (List.exists (fun (s : External_plugins.shortcut_contribution) ->
              s.External_plugins.sc_id = "k1"
              && s.External_plugins.sc_key = "F4") c.External_plugins.shortcuts);
       check "external toolbar contribution registered"
         (List.exists (fun (t : External_plugins.toolbar_contribution) ->
              t.External_plugins.tc_id = "t1") c.External_plugins.toolbar);
       check "external left sidebar panel registered"
         (match c.External_plugins.left_sidebar with
          | Some p ->
              p.External_plugins.pn_id = "left"
              && List.length p.External_plugins.pn_items = 2
          | None -> false);
       check "external right sidebar tab registered"
         (match List.find_opt (fun (p : External_plugins.panel) ->
                    p.External_plugins.pn_id = "tab") c.External_plugins.right_tabs
          with
          | Some p -> List.length p.External_plugins.pn_items = 1
          | None -> false);
       check "external rich right sidebar tab registered"
         (match List.find_opt (fun (p : External_plugins.panel) ->
                    p.External_plugins.pn_id = "rich") c.External_plugins.right_tabs
          with
          | Some p ->
              (match p.External_plugins.pn_items with
               | [prog; table; image; sep] ->
                   abs_float (prog.External_plugins.pi_percent -. 40.0) < 0.001
                   && List.length table.External_plugins.pi_columns = 2
                   && (match List.nth_opt table.External_plugins.pi_columns 0 with
                       | Some col -> col.External_plugins.tc_label_key = Some "col.name"
                       | None -> false)
                   && List.length table.External_plugins.pi_rows = 2
                   && (match List.nth_opt table.External_plugins.pi_rows 1 with
                       | Some row ->
                           (match List.nth_opt row 1 with
                            | Some cell -> cell.External_plugins.tcell_text = "2"
                            | None -> false)
                       | None -> false)
                   && image.External_plugins.pi_path = "assets/icon.png"
                   && image.External_plugins.pi_width = 64
                   && image.External_plugins.pi_height = 32
                   && sep.External_plugins.pi_kind = "separator"
               | _ -> false)
          | None -> false)
   | None -> check "external active contributions present" false);
  commands := [];
  External_plugins.invoke "exttest" "s1"
    (`Assoc [("selection", `Assoc [("text", `String "hello")])]);
  check "external invoke returns commands"
    (wait_for (fun () -> !commands <> []) 6.0);
  (match !commands with
   | (pid, cmds) :: _ ->
       eq_str "external command plugin id" pid "exttest";
       (match cmds with
        | [`Assoc f] ->
            check "external command notify type"
              (List.assoc_opt "cmd" f = Some (`String "notify"));
            check "external command message"
              (List.assoc_opt "message" f
               = Some (`String "INVOKED:s1:hello"))
        | _ -> check "external command shape" false)
   | [] -> check "external command received" false);
  External_plugins.set_enabled_persistent ~save_setting "exttest" false;
  check "external disable persisted"
    (List.mem ("plugin.external.exttest", "0") !saved);
  check "external disabled hides contributions"
    (External_plugins.active_contributions () = []);
  check "external disabled summary"
    (match External_plugins.list_plugins () with
     | [p] -> not p.External_plugins.s_enabled
     | _ -> false);
  External_plugins.set_enabled_persistent ~save_setting "exttest" true;
  check "external re-enabled registers" (wait_for registered 6.0);
  External_plugins.get_setting_ref := (fun k -> List.assoc_opt k !saved);
  check "external reload_plugin" (External_plugins.reload_plugin "exttest");
  check "external reloaded plugin registers" (wait_for registered 6.0);
  check "external uninstall removes plugin" (External_plugins.uninstall "exttest");
  check "external uninstall removes files" (not (Sys.file_exists pdir));
  eq_int "external list empty after uninstall"
    (List.length (External_plugins.list_plugins ())) 0;
  (* sha256 manifest validation & zip installation *)
  (match
     External_plugins.parse_manifest
       (`Assoc [
          ("id", `String "badsha");
          ("api_version", `Int 1);
          ("entrypoint", `String "x");
          ("sha256", `String "not-a-hash");
        ])
   with
   | Error msg -> check "external manifest rejects bad sha256"
       (contains_sub msg "sha256")
   | Ok _ -> check "external manifest rejects bad sha256" false);
  (match
     External_plugins.parse_manifest
       (`Assoc [
          ("id", `String "badsig");
          ("api_version", `Int 1);
          ("entrypoint", `String "x");
          ("signature", `Assoc [
             ("algorithm", `String "rsa");
             ("public_key", `String (String.make 64 'a'));
             ("value", `String (String.make 128 'b'));
           ]);
        ])
   with
   | Error msg -> check "external manifest rejects unsupported signature algorithm"
       (contains_sub msg "signature")
   | Ok _ -> check "external manifest rejects unsupported signature algorithm" false);
  check "plugin signing canonical json"
    (Plugin_signing.canonical_json
       (`Assoc [
          ("b", `List [`Int 1; `String "x\ny"]);
          ("a", `Assoc [
             ("z", `Bool true);
             ("k", `String "q\"\\");
           ]);
        ])
     = {|{"a":{"k":"q\"\\","z":true},"b":[1,"x\ny"]}|});
  let make_zip ~src ~dst =
    try
      let z = Zip.open_out dst in
      let rec walk dir prefix =
        Array.iter (fun name ->
          let full = Filename.concat dir name in
          if Sys.is_directory full then walk full (prefix ^ name ^ "/")
          else
            Zip.add_entry (read_text full) z (prefix ^ name)
        ) (Sys.readdir dir)
      in
      walk src "";
      Zip.close_out z;
      true
    with _ -> false
  in
  let make_src dir pid sha =
    mkdir_p dir;
    write_file (Filename.concat dir "manifest.json")
      (Yojson.Basic.to_string
         (`Assoc [
           ("id", `String pid);
           ("name", `String "Zip Test");
           ("version", `String "1.0.0");
           ("description", `String "Zip test plugin");
           ("api_version", `Int 1);
           ("runtime", `String "process");
           ("entrypoint", `String python_exe);
           ("args", `List [`String "${plugin_dir}/plugin.py"]);
           ("sha256", `String sha);
         ]));
    write_file (Filename.concat dir "plugin.py")
      {ext|import sys, json
for line in sys.stdin:
    try:
        msg = json.loads(line)
    except Exception:
        continue
    if msg.get("type") == "init":
        sys.stdout.write(json.dumps({"type": "register"}) + "\n")
        sys.stdout.flush()
    elif msg.get("type") == "shutdown":
        break
|ext}
  in
  let py_sha = Sha256.digest_file_hex python_exe in
  let good_src = Filename.concat base "zip_src_good" in
  let good_zip = Filename.concat base "ziptest.zip" in
  make_src good_src "ziptest" py_sha;
  check "external make zip" (make_zip ~src:good_src ~dst:good_zip);
  (match External_plugins.install_zip good_zip with
   | Ok (pid, name) ->
       eq_str "external install zip id" pid "ziptest";
       eq_str "external install zip name" name "Zip Test"
   | Error msg -> check ("external install zip ok: " ^ msg) false);
  check "external install zip files present"
    (Sys.file_exists
       (Filename.concat base "plugins/ziptest/plugin.py"));
  check "external install zip listed"
    (List.exists (fun (p : External_plugins.plugin_summary) ->
         p.External_plugins.s_id = "ziptest")
       (External_plugins.list_plugins ()));
  ignore (External_plugins.uninstall "ziptest");
  let bad_src = Filename.concat base "zip_src_bad" in
  let bad_zip = Filename.concat base "zipbad.zip" in
  make_src bad_src "zipbad" (String.make 64 '0');
  check "external make bad zip" (make_zip ~src:bad_src ~dst:bad_zip);
  (match External_plugins.install_zip bad_zip with
   | Error msg ->
       check "external install rejects sha256 mismatch"
         (contains_sub msg "sha256 mismatch")
   | Ok _ -> check "external install rejects sha256 mismatch" false);
  check "external failed install not listed"
    (not (List.exists (fun (p : External_plugins.plugin_summary) ->
          p.External_plugins.s_id = "zipbad")
        (External_plugins.list_plugins ())));
  (* 签名包：keygen -> pack-plugin --key -> install -> 验证；篡改拒绝 *)
  let key_path = Filename.concat base "signing_key.json" in
  let key_rc = run_cmd python_exe
    ["tools/plugin_signing.py"; "keygen"; "-o"; key_path; "--force"]
  in
  eq_int "plugin signing keygen exit" key_rc 0;
  let pubkey_hex =
    try
      match Yojson.Basic.from_file key_path with
      | `Assoc f ->
          (match List.assoc_opt "public_key" f with
           | Some (`String s) -> s
           | _ -> "")
      | _ -> ""
    with _ -> ""
  in
  check "plugin signing keygen public key" (String.length pubkey_hex = 64);
  let sign_src = Filename.concat base "sign_src" in
  let sign_zip = Filename.concat base "signtest.zip" in
  make_src sign_src "signtest" py_sha;
  let pack_rc = run_cmd python_exe
    ["tools/pack-plugin.py"; sign_src; "-o"; sign_zip; "--key"; key_path]
  in
  eq_int "plugin signing pack exit" pack_rc 0;
  (match External_plugins.install_zip sign_zip with
   | Ok (pid, _name) -> eq_str "signed plugin installed id" pid "signtest"
   | Error msg -> check ("signed plugin install ok: " ^ msg) false);
  (match List.find_opt (fun (p : External_plugins.plugin_summary) ->
       p.External_plugins.s_id = "signtest")
       (External_plugins.list_plugins ()) with
   | Some p ->
       check "signed plugin marked signed"
         (p.External_plugins.s_signed
          && p.External_plugins.s_signer = Some pubkey_hex)
   | None -> check "signed plugin listed" false);
  check "plugin_signing verify dir valid"
    (match Plugin_signing.verify_dir
             (Filename.concat base "plugins/signtest") with
     | Plugin_signing.Valid pk -> pk = pubkey_hex
     | _ -> false);
  let bad_sign_src = Filename.concat base "sign_src_bad" in
  let bad_sign_zip = Filename.concat base "signtest_bad.zip" in
  mkdir_p bad_sign_src;
  write_file (Filename.concat bad_sign_src "manifest.json")
    (read_text (Filename.concat base "plugins/signtest/manifest.json"));
  write_file (Filename.concat bad_sign_src "plugin.py") "tampered = True\n";
  check "signed make tamper zip"
    (make_zip ~src:bad_sign_src ~dst:bad_sign_zip);
  (match External_plugins.install_zip bad_sign_zip with
   | Error msg ->
       check "signed install rejects tampered package"
         (contains_sub msg "signature")
   | Ok _ -> check "signed install rejects tampered package" false);
  ignore (External_plugins.uninstall "signtest");
  check "signed plugin uninstall removed"
    (not (Sys.file_exists (Filename.concat base "plugins/signtest")));
  let bad_dir = Filename.concat base "plugins/badext" in
  mkdir_p bad_dir;
  write_file (Filename.concat bad_dir "manifest.json")
    {ext|{"id":"badext","api_version":999,"entrypoint":"x"}|ext};
  External_plugins.scan_plugins ~data_dir:base ~host_version:"1.2.0.0";
  (match External_plugins.list_plugins () with
   | [p] ->
       check "external invalid manifest reported"
         (not p.External_plugins.s_valid
          && p.External_plugins.s_error <> None)
   | _ -> check "external invalid manifest reported list" false);
  (* 声明式弹窗表单控件解析 *)
  let controls =
    External_plugins.parse_dialog_controls [
      ("input", `Assoc [
        ("label", `String "Name"); ("label_key", `String "dlg.name");
        ("placeholder", `String "ph"); ("value", `String "abc");
        ("max_chars", `Int 9999)]);
      ("controls", `List [
        `Assoc [("kind", `String "checkbox"); ("id", `String "upper");
                ("label", `String "Upper"); ("label_key", `String "dlg.upper");
                ("checked", `Bool true)];
        `Assoc [("kind", `String "select"); ("id", `String "style");
                ("label", `String "Style"); ("value", `String "brackets");
                ("options", `List [
                  `String "plain";
                  `Assoc [("value", `String "brackets");
                          ("label", `String "Brackets");
                          ("label_key", `String "dlg.brackets")]])];
        `Assoc [("kind", `String "select"); ("id", `String "badvalue");
                ("value", `String "missing");
                ("options", `List [
                  `Assoc [("value", `String "a"); ("label", `String "A")];
                  `String "b"])];
        `Assoc [("kind", `String "input"); ("id", `String "note");
                ("placeholder", `String "type"); ("max_chars", `Int 0)];
      ])
    ]
  in
  check "dialog controls count" (List.length controls = 5);
  (match controls with
   | [Dialog_input legacy; Dialog_checkbox cb; Dialog_select sel;
      Dialog_select badsel; Dialog_input note] ->
       check "dialog legacy input fields"
         (legacy.di_id = "input" && legacy.di_label = "Name"
          && legacy.di_label_key = Some "dlg.name"
          && legacy.di_placeholder = "ph" && legacy.di_value = "abc"
          && legacy.di_max_chars = 500);
       check "dialog checkbox fields"
         (cb.dcb_id = "upper" && cb.dcb_label = "Upper"
          && cb.dcb_label_key = Some "dlg.upper" && cb.dcb_checked);
       check "dialog select fields"
         (sel.dsel_id = "style" && sel.dsel_label = "Style"
          && sel.dsel_value = "brackets"
          && List.length sel.dsel_options = 2
          && (match List.nth_opt sel.dsel_options 1 with
              | Some o -> o.dso_value = "brackets"
                          && o.dso_label = "Brackets"
                          && o.dso_label_key = Some "dlg.brackets"
              | None -> false));
       check "dialog select invalid value falls back to first option"
         (badsel.dsel_value = "a");
       check "dialog input max_chars lower clamp"
         (note.di_id = "note" && note.di_max_chars = 1)
   | _ -> check "dialog controls order/types" false);
  (match External_plugins.parse_panel_item
      (`Assoc [("kind", `String "progress"); ("value", `String "62.5")]) with
   | Some it -> check "panel progress parses string value"
       (abs_float (it.External_plugins.pi_percent -. 62.5) < 0.001)
   | None -> check "panel progress parses string value" false);
  (match External_plugins.parse_panel_item
      (`Assoc [("kind", `String "progress"); ("percent", `Int 150)]) with
   | Some it -> check "panel progress clamps percent"
       (abs_float (it.External_plugins.pi_percent -. 100.0) < 0.001)
   | None -> check "panel progress clamps percent" false);
  (match External_plugins.parse_panel_item
      (`Assoc [("kind", `String "button"); ("label", `String "X")]) with
   | None -> check "panel button without action skipped" true
   | Some _ -> check "panel button without action skipped" false);
  (* 布局 DSL、交互式表格与远程图片字段 *)
  let spacer_json =
    `Assoc [("kind", `String "spacer"); ("size", `Int 12)]
  in
  let card_json =
    `Assoc [
      ("kind", `String "card"); ("title", `String "Card");
      ("padding", `Int 4); ("items", `List [spacer_json]);
    ]
  in
  let left_json =
    `Assoc [
      ("kind", `String "text"); ("text", `String "Left");
      ("flex", `Float 2.0); ("align", `String "Center");
    ]
  in
  let row_json =
    `Assoc [
      ("kind", `String "row"); ("gap", `Int 6);
      ("items", `List [left_json; card_json]);
    ]
  in
  (match External_plugins.parse_panel_item row_json with
   | Some row ->
       check "panel row dsl fields"
         (row.External_plugins.pi_kind = "row"
          && row.External_plugins.pi_gap = 6
          && List.length row.External_plugins.pi_children = 2);
       (match row.External_plugins.pi_children with
        | [left_item; card] ->
            check "panel row child flex/align"
              (abs_float (left_item.External_plugins.pi_flex -. 2.0) < 0.001
               && left_item.External_plugins.pi_align = "center");
            check "panel card fields"
              (card.External_plugins.pi_kind = "card"
               && card.External_plugins.pi_label = "Card"
               && card.External_plugins.pi_padding = 4);
            (match card.External_plugins.pi_children with
             | [spacer] ->
                 check "panel spacer size"
                   (spacer.External_plugins.pi_kind = "spacer"
                    && spacer.External_plugins.pi_size = 12)
             | _ -> check "panel card child spacer" false)
        | _ -> check "panel row children" false)
   | None -> check "panel row dsl parsed" false);
  (match External_plugins.parse_panel_item
      (`Assoc [
         ("kind", `String "table");
         ("id", `String "tbl");
         ("sortable", `Bool true);
         ("sort_column", `Int 1);
         ("sort_desc", `Bool true);
         ("sort_action", `String "sort_tbl");
         ("action", `String "row_tbl");
         ("columns", `List [`String "A"; `String "B"]);
         ("rows", `List [`List [`String "x"; `String "y"]])]) with
   | Some tbl ->
       check "panel interactive table fields"
         (tbl.External_plugins.pi_id = "tbl"
          && tbl.External_plugins.pi_sortable
          && tbl.External_plugins.pi_sort_column = 1
          && tbl.External_plugins.pi_sort_desc
          && tbl.External_plugins.pi_sort_action = "sort_tbl"
          && tbl.External_plugins.pi_action = "row_tbl")
   | None -> check "panel interactive table parsed" false);
  (match External_plugins.parse_panel_item
      (`Assoc [
         ("kind", `String "image");
         ("url", `String "https://example.com/a.png");
         ("animated", `Bool true)]) with
   | Some it ->
       check "panel remote image fields"
         (it.External_plugins.pi_url = "https://example.com/a.png"
          && it.External_plugins.pi_animated)
   | None -> check "panel remote image parsed" false);
  (match External_plugins.parse_panel_item
      (`Assoc [("kind", `String "progress"); ("percent", `Int 30);
               ("animated", `Bool true)]) with
   | Some it -> check "panel progress animated" it.External_plugins.pi_animated
   | None -> check "panel progress animated parsed" false);
  (* 多选控件解析 *)
  (match External_plugins.parse_dialog_controls [
       ("controls", `List [
         `Assoc [
           ("kind", `String "multiselect");
           ("id", `String "tags");
           ("label", `String "Tags");
           ("values", `List [`String "a"; `String "bad"; `String "a"]);
           ("options", `List [
             `String "a";
             `Assoc [("value", `String "b"); ("label", `String "B")]])];
       ])
     ] with
   | [Dialog_multiselect ms] ->
       check "dialog multiselect fields"
         (ms.dms_id = "tags" && ms.dms_label = "Tags"
          && ms.dms_values = ["a"]
          && List.length ms.dms_options = 2)
   | _ -> check "dialog multiselect parse" false);
  check "remote image cache path deterministic"
    (External_plugins.image_cache_path "https://example.com/a.png"
     = External_plugins.image_cache_path "https://example.com/a.png");
  check "remote image cache path differs by url"
    (External_plugins.image_cache_path "https://example.com/a.png"
     <> External_plugins.image_cache_path "https://example.com/b.png");
  check "valid http url checks"
    (External_plugins.valid_http_url "https://example.com/a.png"
     && External_plugins.valid_http_url "http://127.0.0.1:8080/a.png"
     && not (External_plugins.valid_http_url "ftp://example.com/a.png")
     && not (External_plugins.valid_http_url "https://example.com/a b.png"));
  check "looks_like_image detection"
    (External_plugins.looks_like_image "\137PNG\r\n\026\nrest"
     && not (External_plugins.looks_like_image "<html></html>")
     && External_plugins.looks_like_image "<svg xmlns=\"x\"></svg>");
  (* 权限裁剪与指令权限 *)
  let full_contrib =
    External_plugins.parse_contributions (`Assoc [
      ("menu_items", `List [`Assoc [("id", `String "m")]]);
      ("toolbar_items", `List [`Assoc [("id", `String "t")]]);
      ("shortcuts", `List [
        `Assoc [("id", `String "k"); ("key", `String "F4");
                ("ctrl", `Bool true)]]);
      ("selection_items", `List [`Assoc [("id", `String "s")]]);
      ("left_sidebar", `Assoc [("id", `String "l")]);
      ("right_sidebar_tabs", `List [`Assoc [("id", `String "r")]]);
    ])
  in
  let c_menu_only =
    External_plugins.filter_contributions ["ui.menu"] full_contrib
  in
  check "permission filter keeps ui.menu only"
    (List.length c_menu_only.External_plugins.menu = 1
     && c_menu_only.External_plugins.toolbar = []
     && c_menu_only.External_plugins.shortcuts = []
     && c_menu_only.External_plugins.selection = []
     && c_menu_only.External_plugins.left_sidebar = None
     && c_menu_only.External_plugins.right_tabs = []);
  let c_all = External_plugins.filter_contributions [] full_contrib in
  check "legacy empty permissions keep all contributions"
    (List.length c_all.External_plugins.menu = 1
     && List.length c_all.External_plugins.toolbar = 1
     && List.length c_all.External_plugins.shortcuts = 1
     && List.length c_all.External_plugins.selection = 1
     && c_all.External_plugins.left_sidebar <> None
     && List.length c_all.External_plugins.right_tabs = 1);
  let c_panel =
    External_plugins.filter_contributions ["ui.panel"] full_contrib
  in
  check "permission filter keeps ui.panel only"
    (c_panel.External_plugins.menu = []
     && c_panel.External_plugins.left_sidebar <> None
     && List.length c_panel.External_plugins.right_tabs = 1);
  check "permission command rules"
    (External_plugins.permissions_allow_command [] "show_dialog"
     && External_plugins.permissions_allow_command ["ui.dialog"] "show_dialog"
     && not (External_plugins.permissions_allow_command ["ui.menu"] "show_dialog")
     && not (External_plugins.permissions_allow_command ["ui.menu"] "notify")
     && External_plugins.permissions_allow_command ["ui.menu"] "refresh");
  (* 日志末尾读取 *)
  let log_file = Filename.concat base "tail.log" in
  write_file log_file "l1\r\nl2\nl3\nl4\n";
  eq_str "read_log_tail last lines"
    (External_plugins.read_log_tail ~max_lines:2 log_file) "l3\nl4";
  eq_str "read_log_tail max_bytes drops partial line"
    (External_plugins.read_log_tail ~max_bytes:8 log_file) "l3\nl4";
  eq_str "read_log_tail missing file"
    (External_plugins.read_log_tail (Filename.concat base "no_such.log")) "";
  let stamp_dir = Filename.concat base "stamp_test" in
  mkdir_p stamp_dir;
  let stamp_file = Filename.concat stamp_dir "a.txt" in
  write_file stamp_file "1";
  let s1 = External_plugins.plugin_dir_stamp stamp_dir in
  Unix.sleepf 0.05;
  write_file stamp_file "2";
  let s2 = External_plugins.plugin_dir_stamp stamp_dir in
  check "plugin_dir_stamp detects changes" (s2 > s1);
  write_file (Filename.concat stamp_dir "plugin.log") "log";
  let s3 = External_plugins.plugin_dir_stamp stamp_dir in
  check "plugin_dir_stamp ignores plugin.log" (s3 = s2);
  (* 插件脚手架生成器 *)
  let gen_dir = Filename.concat base "generated_plugin" in
  if Sys.file_exists "tools/new-plugin.py" then begin
    let run_generator args =
      let argv = Array.of_list (python_exe :: ("tools/new-plugin.py" :: args)) in
      let pid =
        Unix.create_process python_exe argv Unix.stdin Unix.stdout Unix.stderr
      in
      match snd (Unix.waitpid [] pid) with
      | Unix.WEXITED c -> c
      | _ -> -1
    in
    let rc = run_generator
      [gen_dir; "--id"; "com.test.generated"; "--name"; "Generated Plugin";
       "--description"; "Generated test"]
    in
    eq_int "new-plugin scaffold exit" rc 0;
    let parsed =
      try
        if Sys.file_exists (Filename.concat gen_dir "manifest.json") then
          External_plugins.parse_manifest
            (Yojson.Basic.from_file (Filename.concat gen_dir "manifest.json"))
        else Error "manifest missing"
      with exn -> Error (Printexc.to_string exn)
    in
    (match parsed with
     | Ok m ->
         eq_str "new-plugin manifest id"
           m.External_plugins.m_id "com.test.generated";
         eq_str "new-plugin manifest name"
           m.External_plugins.m_name "Generated Plugin";
         check "new-plugin manifest args"
           (m.External_plugins.m_args = ["${plugin_dir}/plugin.py"]);
         check "new-plugin manifest permissions"
           (List.length m.External_plugins.m_permissions = 6);
         check "new-plugin i18n en present"
           (Sys.file_exists (Filename.concat gen_dir "i18n/en.json"));
         check "new-plugin plugin.py present"
           (Sys.file_exists (Filename.concat gen_dir "plugin.py"))
     | Error msg -> check ("new-plugin manifest parse: " ^ msg) false);
    let rc2 = run_generator [gen_dir; "--id"; "com.test.generated"] in
    check "new-plugin refuses non-empty target" (rc2 <> 0);
    let gen_node = Filename.concat base "generated_node_plugin" in
    let rc3 = run_generator
      [gen_node; "--id"; "com.test.generated_node";
       "--name"; "Node Generated"; "--template"; "node"]
    in
    eq_int "new-plugin node scaffold exit" rc3 0;
    let node_parsed =
      try
        if Sys.file_exists (Filename.concat gen_node "manifest.json") then
          External_plugins.parse_manifest
            (Yojson.Basic.from_file (Filename.concat gen_node "manifest.json"))
        else Error "manifest missing"
      with exn -> Error (Printexc.to_string exn)
    in
    (match node_parsed with
     | Ok m ->
         check "new-plugin node manifest args"
           (m.External_plugins.m_args = ["${plugin_dir}/plugin.js"]);
         check "new-plugin node plugin.js present"
           (Sys.file_exists (Filename.concat gen_node "plugin.js"));
         check "new-plugin node i18n present"
           (Sys.file_exists (Filename.concat gen_node "i18n/zh-CN.json"))
     | Error msg -> check ("new-plugin node manifest parse: " ^ msg) false)
  end else check "tools/new-plugin.py exists" false;
  External_plugins.shutdown ();
  rm_rf base

let test_native_plugins () =
  let base =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "lab_native_test_%d" (Unix.getpid ()))
  in
  let rec rm_rf p =
    if Sys.file_exists p then begin
      if Sys.is_directory p then begin
        Array.iter (fun n -> rm_rf (Filename.concat p n)) (Sys.readdir p);
        (try Unix.rmdir p with _ -> ())
      end else (try Sys.remove p with _ -> ())
    end
  in
  let rec mkdir_p p =
    if Sys.file_exists p then ()
    else begin
      mkdir_p (Filename.dirname p);
      (try Unix.mkdir p 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
    end
  in
  let write_file p s =
    let oc = open_out_bin p in
    output_string oc s;
    close_out oc
  in
  let read_file p =
    let ic = open_in_bin p in
    Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
      really_input_string ic (in_channel_length ic))
  in
  rm_rf base;
  let pdir = Filename.concat base "plugins/nativetest" in
  mkdir_p pdir;
  let cmxs_src =
    "_build/default/tests/native_plugin_test/native_plugin_test.cmxs"
  in
  check "native test cmxs built" (Sys.file_exists cmxs_src);
  let data = if Sys.file_exists cmxs_src then read_file cmxs_src else "" in
  write_file (Filename.concat pdir "native_plugin_test.cmxs") data;
  write_file (Filename.concat pdir "manifest.json")
    (Yojson.Basic.to_string
       (`Assoc [
          ("id", `String "nativetest");
          ("name", `String "Native Test");
          ("version", `String "1.0.0");
          ("description", `String "Native test plugin");
          ("api_version", `Int 1);
          ("runtime", `String "ocaml-cmxs");
          ("entrypoint", `String "native_plugin_test.cmxs");
          ("abi", `String Plugin_sdk.abi_version);
        ]));
  (match External_plugins.parse_manifest
     (`Assoc [
        ("id", `String "badnative"); ("api_version", `Int 1);
        ("runtime", `String "ocaml-cmxs");
        ("entrypoint", `String "x.cmxs");
      ]) with
   | Error msg -> check "native manifest requires abi" (contains_sub msg "abi")
   | Ok _ -> check "native manifest requires abi" false);
  (match External_plugins.parse_manifest
     (`Assoc [
        ("id", `String "badnative2"); ("api_version", `Int 1);
        ("runtime", `String "ocaml-cmxs");
        ("entrypoint", `String "x.cmxs");
        ("abi", `String "labb-native-sdk-999");
      ]) with
   | Error msg ->
       check "native manifest rejects wrong abi" (contains_sub msg "ABI")
   | Ok _ -> check "native manifest rejects wrong abi" false);
  External_plugins.scan_plugins ~data_dir:base ~host_version:"1.2.0.0";
  External_plugins.load_enabled_states ~get_setting:(fun _ -> None);
  External_plugins.set_host_state ~language:"en" ~theme:"light";
  External_plugins.refresh_ui_ref := (fun () -> ());
  External_plugins.start_enabled_plugins ();
  (match External_plugins.list_plugins () with
   | [p] ->
       check "native plugin running"
         (p.External_plugins.s_id = "nativetest"
          && p.External_plugins.s_runtime = "ocaml-cmxs"
          && p.External_plugins.s_running
          && p.External_plugins.s_error = None)
   | _ -> check "native plugin listed" false);
  (match Native_plugins.active_plugins () with
   | [("nativetest", plugin)] ->
       eq_str "native plugin name"
         plugin.Plugin_sdk.name "Native Test Plugin";
       check "native plugin contributions"
         (List.length plugin.Plugin_sdk.menu = 1
          && List.length plugin.Plugin_sdk.toolbar = 1
          && List.length plugin.Plugin_sdk.shortcuts = 1
          && List.length plugin.Plugin_sdk.selection = 1
          && List.length plugin.Plugin_sdk.right_tabs = 1)
   | _ -> check "native plugin active registry" false);
  let saved = ref [] in
  let save_setting k v = saved := (k, v) :: !saved in
  External_plugins.get_setting_ref := (fun k -> List.assoc_opt k !saved);
  External_plugins.set_enabled_persistent ~save_setting "nativetest" false;
  check "native plugin disabled inactive"
    (Native_plugins.active_plugins () = []);
  (match External_plugins.list_plugins () with
   | [p] ->
       check "native plugin stopped summary"
         (not p.External_plugins.s_running)
   | _ -> check "native plugin stopped summary list" false);
  External_plugins.set_enabled_persistent ~save_setting "nativetest" true;
  check "native plugin re-enabled reuses module"
    (match Native_plugins.active_plugins () with
     | [("nativetest", _)] -> true
     | _ -> false);
  Unix.sleepf 0.05;
  let cmxs_path = Filename.concat pdir "native_plugin_test.cmxs" in
  (try
     let now = Unix.gettimeofday () in
     Unix.utimes cmxs_path (now +. 10.0) (now +. 10.0)
   with _ -> ());
  check "native reload plugin returns"
    (External_plugins.reload_plugin "nativetest");
  (match External_plugins.list_plugins () with
   | [p] ->
       check "native changed module requires restart"
         ((match p.External_plugins.s_error with
           | Some e ->
               contains_sub e "restart" || contains_sub e "already loaded"
           | None -> false)
          || not p.External_plugins.s_running)
   | _ -> check "native changed reload listed" false);
  External_plugins.shutdown ();
  rm_rf base

let test_tls_deps () =
  (match Tls_support.probe () with
   | Ok _ -> check "tls dependency probe" true
   | Error msg -> check ("tls dependency probe: " ^ msg) false);
  let missing_ca = Filename.concat (Filename.get_temp_dir_name ()) "labb_missing_ca.pem" in
  check "tls missing ca file rejected"
    (match Tls_support.validate_ca_file missing_ca with
     | Error _ -> true
     | Ok () -> false);
  Tls_support.set_custom_ca_file (Some missing_ca);
  check "tls invalid custom ca rejected"
    (match Tls_support.client_authenticator () with
     | Error _ -> true
     | Ok _ -> false);
  Tls_support.set_custom_ca_file None

let test_classroom () =
  let module P = Classroom_protocol in
  let module S = Classroom_session in
  let base =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "lab_classroom_test_%d" (Unix.getpid ()))
  in
  let rec rm_rf p =
    if Sys.file_exists p then begin
      if Sys.is_directory p then begin
        Array.iter (fun n -> rm_rf (Filename.concat p n)) (Sys.readdir p);
        (try Unix.rmdir p with _ -> ())
      end else (try Sys.remove p with _ -> ())
    end
  in
  let write_file p content =
    let oc = open_out_bin p in
    output_string oc content;
    close_out oc
  in
  let wait_until pred timeout =
    let deadline = Unix.gettimeofday () +. timeout in
    let rec loop () =
      if pred () then true
      else if Unix.gettimeofday () >= deadline then false
      else (Unix.sleepf 0.05; loop ())
    in
    loop ()
  in
  let free_port () =
    let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    let port =
      match Unix.getsockname s with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close s;
    port
  in
  rm_rf base;
  (try Unix.mkdir base 0o755 with _ -> ());
  (* 房间码 *)
  let rc = P.generate_room_code () in
  check "classroom room code valid" (P.room_code_valid rc);
  eq_int "classroom room code length" (String.length rc) 6;
  check "classroom room code normalize"
    (P.normalize_room_code (" " ^ String.lowercase_ascii rc ^ " ") = rc
     && not (P.room_code_valid "ABCDE")
     && not (P.room_code_valid "ABC0O1"));
  (* 教材指纹 *)
  let f1 = Filename.concat base "book1.txt" in
  let f2 = Filename.concat base "book2.txt" in
  write_file f1 "hello classroom book content";
  write_file f2 "hello classroom book content";
  let fp1 = P.book_fingerprint f1 in
  let fp2 = P.book_fingerprint f2 in
  check "classroom book fingerprint stable"
    (String.length fp1 = 64 && fp1 = fp2);
  write_file f2 "different classroom book content";
  check "classroom book fingerprint differs"
    (P.book_fingerprint f2 <> fp1);
  check "classroom missing file fingerprint empty"
    (P.book_fingerprint (Filename.concat base "missing.txt") = "");
  (* 消息编解码往返 *)
  let book =
    { P.bi_hash = fp1; bi_title = "Classroom Book"; bi_author = "Author" }
  in
  let hl =
    { P.hl_chapter = 2; hl_start = 10; hl_end = 20;
      hl_color = "#FFE066"; hl_style = "highlight" }
  in
  let member =
    { P.m_id = "stu-1"; m_name = "Alice"; m_role = "student";
      m_book_hash = fp1; m_book_title = "Classroom Book" }
  in
  let chat =
    { P.c_id = "c1"; c_from = "Alice"; c_role = "student";
      c_text = "hello"; c_page = 5; c_ts = 123.5 }
  in
  let quiz_json =
    Yojson.Basic.from_string
      {|{"id":"qtest","title":"Test Quiz","time_limit":60,"questions":[
       {"id":"q1","kind":"single","prompt":"1+1?","options":["1","2"],"answer":1},
       {"id":"q2","kind":"multiple","prompt":"even?","options":["2","3","4"],"answer":[0,2]},
       {"id":"q3","kind":"truefalse","prompt":"sky is blue","answer":true},
       {"id":"q4","kind":"fill","prompt":"capital?","answer":"Paris"},
       {"id":"q5","kind":"match","prompt":"match items","items":["a","b"],"options":["x","y","z"],"answer":[2,0]},
       {"id":"q6","kind":"order","prompt":"order items","options":["first","second","third"],"answer":[2,0,1]},
       {"id":"q7","kind":"numeric","prompt":"pi?","answer":3.14,"tolerance":0.01}]}|}
  in
  let poll =
    { P.poll_id = "poll-1"; poll_question = "Which?";
      poll_options = ["Option A"; "Option B"; "Option C"]; poll_multi = true }
  in
  (* 版权与合规：高亮不携带正文；旧协议 text 字段解码忽略、编码不输出 *)
  let legacy_hl_json =
    Yojson.Basic.from_string
      {|{"chapter":2,"start":10,"end":20,"color":"#FFE066","style":"highlight","text":"SECRET_BOOK_TEXT"}|}
  in
  check "classroom highlight ignores legacy text"
    (P.highlights_of_json (`List [legacy_hl_json]) = [hl]);
  let legacy_welcome =
    P.Welcome { w_teacher = "Teacher"; w_room = rc; w_page = 5;
                w_total_pages = 10; w_book = book; w_locked = false;
                w_members = [member]; w_highlights = [hl];
                w_audio_token = ""; w_audio_port = 0 }
  in
  let legacy_beacon =
    P.Beacon { b_page = 5; b_total_pages = 10; b_book = book;
               b_locked = false; b_highlights = [hl] }
  in
  let welcome_wire = Yojson.Basic.to_string (P.message_to_json legacy_welcome) in
  let beacon_wire = Yojson.Basic.to_string (P.message_to_json legacy_beacon) in
  check "classroom welcome never serializes book text"
    (not (contains_sub welcome_wire "SECRET_BOOK_TEXT")
     && not (contains_sub welcome_wire "\"text\""));
  check "classroom beacon never serializes book text"
    (not (contains_sub beacon_wire "SECRET_BOOK_TEXT")
     && not (contains_sub beacon_wire "\"text\""));
  let utf8_rep s n = String.concat "" (List.init n (fun _ -> s)) in
  let chat_500 = String.make 500 'a' in
  let chat_501 = String.make 501 'a' in
  check "classroom chat length limit"
    (P.chat_text_valid chat_500
     && not (P.chat_text_valid chat_501)
     && P.chat_text_valid (utf8_rep "中" 500)
     && not (P.chat_text_valid (utf8_rep "中" 501))
     && not (P.chat_text_valid "   "));
  check "classroom chat decoder rejects overlong"
    (match P.message_of_json
             (P.message_to_json (P.Chat { chat with P.c_text = chat_501 })) with
     | Error _ -> true
     | Ok _ -> false);
  check "classroom quiz rejects long prompt"
    (match P.parse_quiz_json (Yojson.Basic.from_string
       (Printf.sprintf
          {|{"questions":[{"kind":"single","prompt":"%s","options":["a","b"],"answer":0}]}|}
          (String.make 1001 'a'))) with
     | Error _ -> true
     | Ok _ -> false);
  check "classroom quiz rejects long option"
    (match P.parse_quiz_json (Yojson.Basic.from_string
       (Printf.sprintf
          {|{"questions":[{"kind":"single","prompt":"p","options":["a","%s"],"answer":0}]}|}
          (String.make 501 'a'))) with
     | Error _ -> true
     | Ok _ -> false);
  check "classroom quiz rejects long title"
    (match P.parse_quiz_json (Yojson.Basic.from_string
       (Printf.sprintf
          {|{"title":"%s","questions":[{"kind":"single","prompt":"p","options":["a","b"],"answer":0}]}|}
          (String.make 201 'a'))) with
     | Error _ -> true
     | Ok _ -> false);
  check "classroom poll rejects long question"
    (match P.poll_of_json
             (Yojson.Basic.from_string
                (Printf.sprintf
                   {|{"id":"p1","question":"%s","options":["a","b"]}|}
                   (String.make 501 'a'))) with
     | None -> true
     | Some _ -> false);
  check "classroom poll rejects long option"
    (match P.poll_of_json
             (Yojson.Basic.from_string
                (Printf.sprintf
                   {|{"id":"p1","question":"q","options":["a","%s"]}|}
                   (String.make 301 'a'))) with
     | None -> true
     | Some _ -> false);
  check "classroom poll limits helper"
    (P.poll_within_limits ~question:"q" ~options:["a"; "b"]
     && not (P.poll_within_limits ~question:"q" ~options:["a"]));
  (match P.parse_quiz_json quiz_json with
   | Error msg -> check ("classroom quiz parse: " ^ msg) false
   | Ok quiz ->
       eq_str "classroom quiz title" quiz.P.quiz_title "Test Quiz";
       eq_int "classroom quiz questions"
         (List.length quiz.P.quiz_questions) 7;
       let answers = [
         Some (P.A_single 1);
         Some (P.A_multiple [2; 0]);
         Some (P.A_truefalse true);
         Some (P.A_fill " paris ");
         Some (P.A_match [2; 0]);
         Some (P.A_order [2; 0; 1]);
         Some (P.A_numeric 3.145);
       ] in
       let results, score = P.grade_quiz quiz answers in
       eq_int "classroom quiz full score" score 7;
       check "classroom quiz grade results"
         (List.length results = 7 && List.for_all (fun b -> b) results);
       (* 数值题容差边界 *)
       (match List.nth_opt quiz.P.quiz_questions 6 with
        | Some q7 ->
            check "classroom numeric within tolerance"
              (P.grade_question q7 (Some (P.A_numeric 3.145)));
            check "classroom numeric outside tolerance"
              (not (P.grade_question q7 (Some (P.A_numeric 3.151))))
        | None -> check "classroom numeric question present" false);
       (* 匹配/排序答案顺序敏感 *)
       (match List.nth_opt quiz.P.quiz_questions 4,
              List.nth_opt quiz.P.quiz_questions 5 with
        | Some q5, Some q6 ->
            check "classroom match wrong order rejected"
              (not (P.grade_question q5 (Some (P.A_match [0; 2]))));
            check "classroom order wrong order rejected"
              (not (P.grade_question q6 (Some (P.A_order [0; 1; 2]))))
        | _ -> check "classroom match/order questions present" false);
       let _, partial =
         P.grade_quiz quiz [
           Some (P.A_single 0); None; Some (P.A_truefalse false);
           Some (P.A_fill "London")]
       in
       eq_int "classroom quiz partial score" partial 0;
       (* 新题型非法题库校验 *)
       (match P.parse_quiz_json
                (Yojson.Basic.from_string
                   {|{"questions":[{"kind":"order","prompt":"bad","options":["a","b"],"answer":[0,0]}]}|})
       with
        | Error _ -> check "classroom order invalid answer rejected" true
        | Ok _ -> check "classroom order invalid answer rejected" false);
       (match P.parse_quiz_json
                (Yojson.Basic.from_string
                   {|{"questions":[{"kind":"match","prompt":"bad","items":["a"],"options":["x","y"],"answer":[1]}]}|})
       with
        | Ok _ -> check "classroom match question accepted" true
        | Error msg -> check ("classroom match question accepted: " ^ msg) false);
       (* 投票校验与统计 *)
       check "classroom poll vote validation single/multi"
         (P.normalize_poll_vote { poll with P.poll_multi = false } [0] = Some [0]
          && P.normalize_poll_vote { poll with P.poll_multi = false } [0; 1] = None
          && P.normalize_poll_vote poll [2; 0; 2] = Some [0; 2]
          && P.normalize_poll_vote poll [] = None
          && P.normalize_poll_vote poll [3] = None);
       let poll_stat =
         P.compute_poll_stat ~total_students:4 poll
           [("stu-1", [0; 2]); ("stu-2", [1]); ("stu-3", [1])]
       in
       check "classroom poll stat counts"
         (poll_stat.P.pst_counts = [1; 2; 1]
          && poll_stat.P.pst_voters = 3
          && poll_stat.P.pst_total_students = 4
          && poll_stat.P.pst_multi = true);
       let msgs = [
         P.Hello { h_name = "Alice"; h_student_id = "stu-1";
                   h_room = rc; h_book = book };
         P.Welcome { w_teacher = "Teacher"; w_room = rc; w_page = 5;
                     w_total_pages = 10; w_book = book; w_locked = false;
                     w_members = [member]; w_highlights = [hl];
                     w_audio_token = "0123456789abcdef"; w_audio_port = 8767 };
         P.Participants [member];
         P.Beacon { b_page = 5; b_total_pages = 10; b_book = book;
                    b_locked = true; b_highlights = [hl] };
         P.Chat chat;
         P.Quiz_start quiz;
         P.Quiz_answer { qa_student_id = "stu-1"; qa_student_name = "Alice";
                         qa_quiz_id = "qtest"; qa_answers = answers;
                         qa_score = 4; qa_total = 4 };
         P.Quiz_stats { qst_quiz_id = "qtest"; qst_total_students = 2;
                        qst_submissions = 1; qst_average = 4.0;
                        qst_per_question = [
                          { P.qs_id = "q1"; qs_prompt = "1+1?";
                            qs_correct = 1; qs_answered = 1;
                            qs_option_counts = Some [0; 1] };
                        ] };
         P.Quiz_end { qe_quiz_id = "qtest" };
         P.Hand_raise { hr_up = true };
         P.Hands [{ P.hand_student_id = "stu-1";
                    hand_student_name = "Alice" }];
         P.Poll_start poll;
         P.Poll_vote { pv_poll_id = "poll-1"; pv_options = [0; 2] };
         P.Poll_stats poll_stat;
         P.Poll_end { pe_poll_id = "poll-1" };
         P.Audio_hello { ah_codecs = ["pcmu"]; ah_udp_port = 8767;
                         ah_pubkey = "dGVzdA==" };
         P.Audio_state {
           P.empty_audio_state with
           ause_enabled = true;
           ause_teacher_muted = false;
           ause_all_muted = false;
           ause_allowed_student_id = "stu-1";
           ause_allowed_student_name = "Alice";
           ause_speaking = "Alice";
           ause_udp_port = 8767;
           ause_muted_ids = ["stu-2"];
           ause_encrypted = true;
           ause_pubkey = "cHVibGlj";
         };
         P.Audio_key { ak_student_id = "stu-1";
                       ak_nonce = "bm9uY2U=";
                       ak_wrapped = "d3JhcA==" };
         P.Audio_floor_request;
         P.Audio_floor_grant { afg_student_id = "stu-1"; afg_allowed = true };
         P.Audio_floor_release;
         P.Audio_mute { am_target_id = ""; am_muted = true };
         P.Error_msg "oops";
         P.Leave; P.Ping; P.Pong;
       ] in
       List.iteri (fun i msg ->
         match P.message_of_json (P.message_to_json msg) with
         | Ok msg2 ->
             check (Printf.sprintf "classroom message roundtrip %d" i)
               (msg2 = msg)
         | Error e ->
             check (Printf.sprintf "classroom message roundtrip %d: %s" i e)
               false) msgs;
       (match P.parse_quiz_json (`Assoc [("questions", `List [])]) with
        | Error _ -> check "classroom quiz rejects empty" true
        | Ok _ -> check "classroom quiz rejects empty" false);
       (* 回环教师 + 两名学生 *)
       let port = free_port () in
       (match S.create_teacher ~name:"Teacher" ~port ~book with
        | Error msg -> check ("classroom teacher create: " ^ msg) false
        | Ok teacher ->
            let room = (S.snapshot teacher).S.snap_room in
            let join name =
              match S.join_student ~name ~host:"127.0.0.1" ~port
                      ~room ~book with
              | Ok st -> st
              | Error msg -> failwith ("join failed: " ^ msg)
            in
            let s1 = join "Alice" in
            let s2 = join "Bob" in
            check "classroom students connected"
              (wait_until (fun () ->
                 let ts = S.snapshot teacher in
                 let s1s = S.snapshot s1 in
                 let s2s = S.snapshot s2 in
                 List.length ts.S.snap_members = 2
                 && s1s.S.snap_status = S.Connected
                 && s2s.S.snap_status = S.Connected)
                 5.0);
            S.publish_beacon teacher ~page:5 ~total_pages:10 ~book
              ~highlights:[hl];
            check "classroom beacon delivered"
              (wait_until (fun () ->
                 let s1s = S.snapshot s1 in
                 s1s.S.snap_page = 5
                 && List.length s1s.S.snap_highlights = 1)
                 5.0);
            S.set_locked teacher true;
            S.publish_beacon teacher ~page:6 ~total_pages:10 ~book
              ~highlights:[];
            check "classroom locked beacon delivered"
              (wait_until (fun () ->
                 let s1s = S.snapshot s1 in
                 s1s.S.snap_page = 6 && s1s.S.snap_locked)
                 5.0);
            check "classroom student chat send"
              (S.add_chat s1 ~page:6 "hello teacher");
            check "classroom teacher receives chat"
              (wait_until (fun () ->
                 List.exists (fun (c : P.chat_message) ->
                     c.P.c_text = "hello teacher")
                   (S.snapshot teacher).S.snap_chat)
                 5.0);
            check "classroom student receives broadcast chat"
              (wait_until (fun () ->
                 List.exists (fun (c : P.chat_message) ->
                     c.P.c_text = "hello teacher")
                   (S.snapshot s2).S.snap_chat)
                 5.0);
            check "classroom teacher chat send"
              (S.add_chat teacher ~page:6 "welcome");
            check "classroom chat rejects overlong"
              (not (S.add_chat teacher ~page:6 chat_501));
            check "classroom poll rejects overlong"
              (let before = (S.snapshot teacher).S.snap_poll in
               S.teacher_start_poll teacher
                 { poll with P.poll_question = String.make 501 'a' };
               (S.snapshot teacher).S.snap_poll = before);
            check "classroom student receives teacher chat"
              (wait_until (fun () ->
                 List.exists (fun (c : P.chat_message) ->
                     c.P.c_text = "welcome")
                   (S.snapshot s1).S.snap_chat)
                 5.0);
            check "classroom student raise hand"
              (S.set_hand_raised s1 true);
            check "classroom hand visible to teacher and students"
              (wait_until (fun () ->
                 let has st =
                   List.exists
                     (fun (h : P.hand) -> h.P.hand_student_name = "Alice")
                     (S.snapshot st).S.snap_hands
                 in
                 has teacher && has s2)
                 5.0);
            S.clear_hands teacher;
            check "classroom clear hands"
              (wait_until (fun () ->
                 (S.snapshot s1).S.snap_hands = [])
                 5.0);
            (* 课堂投票：单选、重复投票拒绝、统计广播、结束 *)
            let live_poll =
              { P.poll_id = "polltest"; poll_question = "Favorite?";
                poll_options = ["A"; "B"; "C"]; poll_multi = false }
            in
            S.teacher_start_poll teacher live_poll;
            check "classroom poll started delivered"
              (wait_until (fun () ->
                 let ts = S.snapshot teacher in
                 let s1s = S.snapshot s1 in
                 let s2s = S.snapshot s2 in
                 ts.S.snap_poll <> None && s1s.S.snap_poll <> None
                 && s2s.S.snap_poll <> None
                 && (match s1s.S.snap_poll_stats with
                     | Some st ->
                         st.P.pst_counts = [0; 0; 0]
                         && st.P.pst_voters = 0
                         && st.P.pst_total_students = 2
                     | None -> false))
                 5.0);
            check "classroom stale poll id rejected"
              (not (S.student_vote_poll ~poll_id:"other-poll" s1 [1]));
            check "classroom student1 vote" (S.student_vote_poll s1 [1]);
            check "classroom student duplicate vote rejected"
              (not (S.student_vote_poll s1 [0]));
            check "classroom student2 vote" (S.student_vote_poll s2 [1]);
            check "classroom poll stats delivered"
              (wait_until (fun () ->
                 let ok (st : P.poll_stat option) =
                   match st with
                   | Some st ->
                       st.P.pst_counts = [0; 2; 0]
                       && st.P.pst_voters = 2
                       && st.P.pst_total_students = 2
                   | None -> false
                 in
                 ok (S.snapshot teacher).S.snap_poll_stats
                 && ok (S.snapshot s1).S.snap_poll_stats
                 && ok (S.snapshot s2).S.snap_poll_stats)
                 5.0);
            check "classroom student vote state"
              (let sn = S.snapshot s1 in
               sn.S.snap_poll_voted && sn.S.snap_poll_my_vote = [1]);
            S.teacher_end_poll teacher;
            check "classroom poll ended delivered"
              (wait_until (fun () ->
                 (S.snapshot s1).S.snap_poll_ended
                 && (S.snapshot s2).S.snap_poll_ended)
                 5.0);
            S.teacher_start_quiz teacher quiz;
            check "classroom quiz started delivered"
              (wait_until (fun () ->
                 match (S.snapshot s1).S.snap_quiz,
                       (S.snapshot s2).S.snap_quiz with
                 | Some q1, Some q2 ->
                     q1.P.quiz_id = "qtest" && q2.P.quiz_id = "qtest"
                 | _ -> false)
                 5.0);
            check "classroom student1 submit quiz"
              (S.student_submit_quiz s1 answers);
            check "classroom student2 submit quiz"
              (S.student_submit_quiz s2 [
                 Some (P.A_single 0); None; Some (P.A_truefalse false);
                 Some (P.A_fill "London")]);
            check "classroom teacher receives quiz submissions"
              (wait_until (fun () ->
                 match (S.snapshot teacher).S.snap_quiz_stats with
                 | Some st ->
                     st.S.st_submissions = 2
                     && abs_float (st.S.st_average -. 3.5) < 0.001
                 | None -> false)
                 5.0);
            (match (S.snapshot teacher).S.snap_quiz_stats with
             | Some st ->
                 (match st.S.st_per_question with
                  | q1 :: _ ->
                      eq_int "classroom quiz q1 correct" q1.P.qs_correct 1
                  | [] -> check "classroom quiz stats nonempty" false)
             | None -> check "classroom quiz stats present" false);
            check "classroom student quiz local score"
              (match (S.snapshot s1).S.snap_quiz_result with
               | Some (_, score) -> score = 7
               | None -> false);
            (match S.save_teacher_results teacher ~data_dir:base with
             | Ok path ->
                 check "classroom quiz results saved" (Sys.file_exists path)
             | Error msg ->
                 check ("classroom quiz results saved: " ^ msg) false);
            (match S.export_classroom_record teacher ~data_dir:base,
                   S.export_classroom_record s1 ~data_dir:base with
             | Ok pt, Ok ps ->
                 let read p =
                   let ic = open_in_bin p in
                   Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
                     really_input_string ic (in_channel_length ic))
                 in
                 check "classroom teacher record exported"
                   (Sys.file_exists pt
                    && contains_sub (read pt) "hello teacher"
                    && contains_sub (read pt) "Favorite?"
                    && contains_sub (read pt) "B. B: 2");
                 check "classroom student record exported"
                   (Sys.file_exists ps
                    && contains_sub (read ps) "Room")
             | _ -> check "classroom record export" false);
            S.teacher_end_quiz teacher;
            check "classroom quiz ended delivered"
              (wait_until (fun () ->
                 (S.snapshot s1).S.snap_quiz_ended) 5.0);
            (* 实时语音：状态机、发言权与 LAN UDP 音频回环 *)
            check "classroom voice token format"
              (let tok = P.generate_audio_token () in
               String.length tok = 16
               && String.for_all (fun c ->
                    (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) tok);
            check "classroom lan voice available"
              ((S.snapshot teacher).S.snap_audio_available
               && (S.snapshot s1).S.snap_audio_available
               && (S.snapshot s2).S.snap_audio_available);
            check "classroom voice enable"
              (S.set_audio_enabled teacher true);
            check "classroom voice state delivered"
              (wait_until (fun () ->
                 (S.snapshot s1).S.snap_audio.P.ause_enabled
                 && (S.snapshot s2).S.snap_audio.P.ause_enabled) 5.0);
            check "classroom voice encrypted key ready"
              (wait_until (fun () ->
                 (S.snapshot teacher).S.snap_audio.P.ause_encrypted
                 && (S.snapshot teacher).S.snap_audio_key_ready
                 && (S.snapshot s1).S.snap_audio_key_ready
                 && (S.snapshot s2).S.snap_audio_key_ready) 5.0);
            check "classroom lan voice transport udp"
              ((S.snapshot teacher).S.snap_audio_transport = "udp"
               && (S.snapshot s1).S.snap_audio_transport = "udp");
            let s1_id = (S.snapshot s1).S.snap_id in
            check "classroom voice request floor" (S.request_audio_floor s1);
            check "classroom voice request visible"
              (wait_until (fun () ->
                 List.exists (fun (h : P.hand) ->
                   h.P.hand_student_id = s1_id)
                   (S.snapshot teacher).S.snap_hands) 5.0);
            check "classroom voice grant floor"
              (S.grant_audio_floor teacher s1_id true);
            check "classroom voice floor delivered"
              (wait_until (fun () ->
                 let s1s = S.snapshot s1 in
                 let s2s = S.snapshot s2 in
                 s1s.S.snap_audio.P.ause_allowed_student_id = s1_id
                 && s2s.S.snap_audio.P.ause_allowed_student_id = s1_id
                 && s1s.S.snap_audio.P.ause_allowed_student_name = "Alice")
                 5.0);
            let payload_a = String.make 160 (Char.chr 0xaa) in
            let payload_b = String.make 160 (Char.chr 0xbb) in
            check "classroom voice not allowed student blocked"
              (not (S.send_audio_frame s2 payload_b));
            check "classroom voice muted teacher blocked"
              (not (S.send_audio_frame teacher payload_a));
            check "classroom voice unmute teacher"
              (S.set_teacher_muted teacher false);
            let s1_frames = ref [] in
            let s2_frames = ref [] in
            let t_frames = ref [] in
            let last_send = ref 0.0 in
            let deadline = Unix.gettimeofday () +. 3.0 in
            while Unix.gettimeofday () < deadline
                  && not (!s1_frames <> [] && !s2_frames <> []
                          && !t_frames <> []) do
              let now = Unix.gettimeofday () in
              if now -. !last_send > 0.15 then begin
                last_send := now;
                ignore (S.send_audio_frame teacher payload_a);
                ignore (S.send_audio_frame s1 payload_b)
              end;
              s1_frames := !s1_frames @ S.poll_audio_frames s1;
              s2_frames := !s2_frames @ S.poll_audio_frames s2;
              t_frames := !t_frames @ S.poll_audio_frames teacher;
              Unix.sleepf 0.03
            done;
            check "classroom voice teacher frame delivered"
              (List.exists (fun (fr : Classroom_audio.frame) ->
                 fr.Classroom_audio.af_speaker = "teacher"
                 && fr.Classroom_audio.af_payload = payload_a) !s1_frames);
            check "classroom voice student frame delivered to teacher"
              (List.exists (fun (fr : Classroom_audio.frame) ->
                 fr.Classroom_audio.af_speaker = s1_id
                 && fr.Classroom_audio.af_payload = payload_b) !t_frames);
            check "classroom voice student frame delivered to peer"
              (List.exists (fun (fr : Classroom_audio.frame) ->
                 fr.Classroom_audio.af_speaker = s1_id
                 && fr.Classroom_audio.af_payload = payload_b) !s2_frames);
            check "classroom voice all mute"
              (S.set_all_audio_muted teacher true);
            check "classroom voice all mute delivered"
              (wait_until (fun () ->
                 (S.snapshot s1).S.snap_audio.P.ause_all_muted
                 && not (S.send_audio_frame s1 payload_b)) 5.0);
            ignore (S.set_all_audio_muted teacher false);
            check "classroom voice student mute"
              (S.mute_audio_student teacher s1_id true);
            check "classroom voice student mute delivered"
              (wait_until (fun () ->
                 List.mem s1_id
                   (S.snapshot s1).S.snap_audio.P.ause_muted_ids) 5.0);
            ignore (S.mute_audio_student teacher s1_id false);
            check "classroom voice release floor"
              (S.release_audio_floor s1);
            check "classroom voice floor cleared"
              (wait_until (fun () ->
                 (S.snapshot teacher).S.snap_audio.P.ause_allowed_student_id
                 = "") 5.0);
            check "classroom voice disable"
              (S.set_audio_enabled teacher false);
            check "classroom voice disabled delivered"
              (wait_until (fun () ->
                 not (S.snapshot s1).S.snap_audio.P.ause_enabled) 5.0);
            S.leave_session s1;
            S.leave_session s2;
            S.leave_session teacher;
            Unix.sleepf 0.2));
  rm_rf base

(** 测试用本地 HTTP 代理：明文代理请求直接返回固定响应；CONNECT 建立真实 TCP 隧道。 *)
let start_test_http_proxy ?(require_auth = false) () =
  let lsock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  (try Unix.setsockopt lsock Unix.SO_REUSEADDR true with _ -> ());
  Unix.bind lsock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen lsock 16;
  let port =
    match Unix.getsockname lsock with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> 0
  in
  let stop = ref false in
  let requests = ref [] in
  let req_mutex = Mutex.create () in
  let record s =
    Mutex.lock req_mutex;
    requests := s :: !requests;
    Mutex.unlock req_mutex
  in
  let get_requests () =
    Mutex.lock req_mutex;
    let r = List.rev !requests in
    Mutex.unlock req_mutex;
    r
  in
  let write_all fd data =
    let len = String.length data in
    let rec loop off =
      if off < len then
        try
          let n = Unix.write_substring fd data off (len - off) in
          if n > 0 then loop (off + n)
        with _ -> ()
    in
    loop 0
  in
  let find_end s =
    let len = String.length s in
    let rec loop i =
      if i + 3 >= len then None
      else if s.[i] = '\r' && s.[i + 1] = '\n' && s.[i + 2] = '\r'
              && s.[i + 3] = '\n'
      then Some i
      else loop (i + 1)
    in
    loop 0
  in
  let read_head fd =
    let buf = Buffer.create 512 in
    let tmp = Bytes.create 4096 in
    let rec loop () =
      let s = Buffer.contents buf in
      match find_end s with
      | Some idx ->
          let head = String.sub s 0 idx in
          let rest =
            String.sub s (idx + 4) (String.length s - idx - 4)
          in
          (head, rest)
      | None ->
          let n = Unix.recv fd tmp 0 4096 [] in
          if n <= 0 then failwith "eof";
          Buffer.add_string buf (Bytes.sub_string tmp 0 n);
          loop ()
    in
    loop ()
  in
  let content_length head =
    String.split_on_char '\n' head
    |> List.fold_left (fun acc line ->
         let l = String.lowercase_ascii (String.trim line) in
         if String.length l >= 15
            && String.sub l 0 15 = "content-length:"
         then
           (match int_of_string_opt
                    (String.trim (String.sub l 15 (String.length l - 15)))
            with
            | Some n -> n
            | None -> acc)
         else acc) 0
  in
  let read_body fd rest cl =
    if cl <= 0 then ""
    else if String.length rest >= cl then String.sub rest 0 cl
    else begin
      let b = Buffer.create cl in
      Buffer.add_string b rest;
      let tmp = Bytes.create 4096 in
      while Buffer.length b < cl do
        let n = Unix.recv fd tmp 0 (min 4096 (cl - Buffer.length b)) [] in
        if n <= 0 then failwith "eof body";
        Buffer.add_string b (Bytes.sub_string tmp 0 n)
      done;
      Buffer.contents b
    end
  in
  let connect_target host port_s =
    let port = int_of_string port_s in
    let addrs =
      Unix.getaddrinfo host (string_of_int port)
        [Unix.AI_SOCKTYPE Unix.SOCK_STREAM]
    in
    let rec try_addrs = function
      | [] -> failwith "target resolve failed"
      | ai :: rest ->
          let s =
            Unix.socket ai.Unix.ai_family ai.Unix.ai_socktype
              ai.Unix.ai_protocol
          in
          (try
             Unix.connect s ai.Unix.ai_addr;
             s
           with _ ->
             (try Unix.close s with _ -> ());
             try_addrs rest)
    in
    try_addrs addrs
  in
  let relay a b =
    let pump src dst =
      try
        let buf = Bytes.create 16384 in
        let rec loop () =
          let n = Unix.recv src buf 0 16384 [] in
          if n > 0 then begin
            let data = Bytes.sub_string buf 0 n in
            let len = String.length data in
            let rec wr off =
              if off < len then
                try
                  let w = Unix.write_substring dst data off (len - off) in
                  if w > 0 then wr (off + w)
                with _ -> ()
            in
            wr 0;
            loop ()
          end
        in
        loop ()
      with _ -> ()
    in
    let done_side src dst =
      pump src dst;
      (try Unix.shutdown src Unix.SHUTDOWN_ALL with _ -> ());
      (try Unix.shutdown dst Unix.SHUTDOWN_ALL with _ -> ())
    in
    ignore (Thread.create (fun () -> done_side a b) ());
    ignore (Thread.create (fun () -> done_side b a) ())
  in
  let handle fd =
    try
      let head, rest = read_head fd in
      let first_line =
        match String.split_on_char '\n' head with
        | l :: _ -> String.trim l
        | [] -> ""
      in
      let lower_head = String.lowercase_ascii head in
      let auth_ok =
        (not require_auth)
        || contains_sub lower_head
             "proxy-authorization: basic dxnlcjpwyxnz"
      in
      let is_connect =
        String.length first_line >= 8
        && String.sub (String.uppercase_ascii first_line) 0 8 = "CONNECT "
      in
      if not auth_ok then begin
        write_all fd
          "HTTP/1.1 407 Proxy Authentication Required\r\nContent-Length: 0\r\nConnection: close\r\n\r\n";
        (try Unix.close fd with _ -> ())
      end else if is_connect then begin
        record head;
        let target =
          match String.split_on_char ' ' first_line with
          | _ :: t :: _ -> t
          | _ -> ""
        in
        (match String.rindex_opt target ':' with
         | None ->
             write_all fd
               "HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\n\r\n";
             (try Unix.close fd with _ -> ())
         | Some i ->
             let host = String.sub target 0 i in
             let port_s =
               String.sub target (i + 1)
                 (String.length target - i - 1)
             in
             (try
                let target_sock = connect_target host port_s in
                write_all fd
                  "HTTP/1.1 200 Connection Established\r\n\r\n";
                relay fd target_sock
              with _ ->
                (try
                   write_all fd
                     "HTTP/1.1 502 Bad Gateway\r\nContent-Length: 0\r\n\r\n"
                 with _ -> ());
                (try Unix.close fd with _ -> ())))
      end else begin
        let cl = content_length head in
        let body = read_body fd rest cl in
        record (head ^ body);
        let resp_body = "proxied-plain" in
        let resp =
          Printf.sprintf
            "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
            (String.length resp_body) resp_body
        in
        write_all fd resp;
        (try Unix.close fd with _ -> ())
      end
    with _ -> (try Unix.close fd with _ -> ())
  in
  let server () =
    while not !stop do
      let r, _, _ =
        try Unix.select [lsock] [] [] 0.2 with _ -> ([], [], [])
      in
      if r <> [] then
        try
          let fd, _ = Unix.accept lsock in
          handle fd
        with _ -> ()
    done
  in
  let th = Thread.create server () in
  let stop_fn () =
    stop := true;
    (try Thread.join th with _ -> ());
    (try Unix.close lsock with _ -> ())
  in
  (port, get_requests, stop_fn)

let test_http_client () =
  let lsock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  (try Unix.setsockopt lsock Unix.SO_REUSEADDR true with _ -> ());
  Unix.bind lsock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen lsock 8;
  let port =
    match Unix.getsockname lsock with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> 0
  in
  let stop = ref false in
  let requests = ref [] in
  let record s = requests := s :: !requests in
  let handle fd =
    let ic = Unix.in_channel_of_descr fd in
    let oc = Unix.out_channel_of_descr fd in
    (try
       let buf = Buffer.create 256 in
       let rec read_headers () =
         let line = input_line ic in
         Buffer.add_string buf line;
         Buffer.add_char buf '\n';
         if String.trim line = "" then () else read_headers ()
       in
       read_headers ();
       let head = Buffer.contents buf in
       let content_length =
         let lines = String.split_on_char '\n' head in
         List.fold_left (fun acc line ->
           let l = String.lowercase_ascii (String.trim line) in
           if String.length l >= 15
              && String.sub l 0 15 = "content-length:"
           then
             (match int_of_string_opt
                      (String.trim (String.sub l 15 (String.length l - 15)))
              with
              | Some n -> n
              | None -> acc)
           else acc) 0 lines
       in
       let body =
         if content_length > 0 then
           really_input_string ic content_length
         else ""
       in
       record (head ^ body);
       let req_line =
         match String.split_on_char '\n' head with
         | x :: _ -> String.trim x
         | [] -> ""
       in
       let path =
         match String.split_on_char ' ' req_line with
         | _ :: p :: _ -> p
         | _ -> "/"
       in
       let resp =
         if path = "/echo" || String.length path >= 6
                            && String.sub path 0 6 = "/echo?"
         then
           "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n5\r\nhello\r\n6\r\n world\r\n0\r\n\r\n"
         else if path = "/redirect" then
           "HTTP/1.1 302 Found\r\nLocation: /final\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
         else if path = "/final" then
           "HTTP/1.1 200 OK\r\nContent-Length: 4\r\nConnection: close\r\n\r\ndone"
         else if path = "/status404" then
           "HTTP/1.1 404 Not Found\r\nContent-Length: 9\r\nConnection: close\r\n\r\nnot found"
         else if path = "/v1/chat/completions" then
           let body =
             "{\"choices\":[{\"message\":{\"content\":\"Hello\"}}]}"
           in
           Printf.sprintf
             "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
             (String.length body) body
         else
           "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok"
       in
       output_string oc resp;
       flush oc
     with _ -> ());
    (try close_in_noerr ic with _ -> ());
    (try close_out_noerr oc with _ -> ())
  in
  let server () =
    while not !stop do
      let r, _, _ =
        try Unix.select [lsock] [] [] 0.2 with _ -> ([], [], [])
      in
      if r <> [] then
        try
          let fd, _ = Unix.accept lsock in
          handle fd
        with _ -> ()
    done
  in
  let th = Thread.create server () in
  let base_url = Printf.sprintf "http://127.0.0.1:%d" port in
  (match
     Http_client.request ~method_:"POST" ~url:(base_url ^ "/echo?x=1")
       ~headers:[("Authorization", "Bearer testtoken");
                 ("Content-Type", "text/plain")]
       ~body:(Some "ping=1") ~timeout_ms:5000
   with
   | Ok (status, body) ->
       eq_int "http client post status" status 200;
       eq_str "http client chunked body" body "hello world"
   | Error msg -> check ("http client post: " ^ msg) false);
  let reqs = !requests in
  (match
     List.find_opt (fun s -> contains_sub s "POST /echo?x=1 HTTP/1.1") reqs
   with
   | Some r ->
       check "http client request header"
         (contains_sub r "Authorization: Bearer testtoken");
       check "http client request content length"
         (contains_sub r "Content-Length: 6");
       check "http client request body" (contains_sub r "ping=1")
   | None -> check "http client captured request" false);
  (match
     Http_client.post_raw ~url:(base_url ^ "/echo?x=1")
       ~content_type:"application/x-www-form-urlencoded"
       ~headers:"Authorization: Bearer abc\r\n" ~body:"a=b"
       ~timeout_ms:5000
   with
   | (200, body) -> check "http client post_raw" (body = "hello world")
   | (status, body) ->
       check
         (Printf.sprintf "http client post_raw got %d: %s" status body)
         false);
  (match
     Translate.translate
       ~config:{ Translate.provider = "openai"; api_key = "mock-key";
                 base_url = base_url ^ "/v1"; model = "mock-model" }
       ~target_pref:"en" ~text:"你好" with
   | Ok r ->
       check "translate over http client"
         (r.Translate.translated_text = "Hello")
   | Error msg -> check ("translate over http client: " ^ msg) false);
  (match
     Http_client.request ~method_:"GET" ~url:(base_url ^ "/redirect")
       ~headers:[] ~body:None ~timeout_ms:5000
   with
   | Ok (status, body) ->
       eq_int "http client redirect status" status 200;
       eq_str "http client redirect body" body "done";
       check "http client redirect followed"
         (List.exists (fun s -> contains_sub s "GET /final HTTP/1.1")
            !requests)
   | Error msg -> check ("http client redirect: " ^ msg) false);
  (match Http_client.fetch ~url:(base_url ^ "/status404") ~timeout_ms:5000 with
   | Error msg -> check "http client fetch 404 error" (contains_sub msg "HTTP 404")
   | Ok _ -> check "http client fetch 404 error" false);
  check "http client fetch rejects bad scheme"
    (match Http_client.fetch ~url:"ftp://example.com/x" ~timeout_ms:1000 with
     | Error _ -> true
     | Ok _ -> false);
  check "http client url parse query"
    (match Http_client.parse_url "https://example.com:8443/a?b=1" with
     | Ok u ->
         u.Http_client.pu_secure && u.Http_client.pu_port = 8443
         && u.Http_client.pu_path = "/a?b=1"
     | Error _ -> false);
  stop := true;
  (try Thread.join th with _ -> ());
  (try Unix.close lsock with _ -> ())

let test_proxy () =
  check "proxy parse host port"
    (match Network_proxy.parse_url "http://127.0.0.1:7890" with
     | Ok p ->
         p.Network_proxy.host = "127.0.0.1"
         && p.Network_proxy.port = 7890
         && p.Network_proxy.auth_header = None
     | Error _ -> false);
  check "proxy parse credentials percent decoding"
    (match
       Network_proxy.parse_url
         "http://user:p%40ss@proxy.local:8080"
     with
     | Ok p ->
         p.Network_proxy.host = "proxy.local"
         && p.Network_proxy.port = 8080
         && p.Network_proxy.auth_header
            = Some ("Basic " ^ Network_proxy.base64_encode "user:p@ss")
     | Error _ -> false);
  check "proxy parse rejects unsupported or invalid urls"
    (match Network_proxy.parse_url "https://127.0.0.1:7890",
           Network_proxy.parse_url "http://127.0.0.1",
           Network_proxy.parse_url "http://:7890" with
     | Error _, Error _, Error _ -> true
     | _ -> false);
  ignore (Network_proxy.set_url "http://127.0.0.1:7890");
  check "proxy set url"
    (match Network_proxy.get_config () with
     | Some p -> p.Network_proxy.host = "127.0.0.1" && p.Network_proxy.port = 7890
     | None -> false);
  check "proxy invalid url preserves configuration"
    ((match Network_proxy.set_url "https://bad" with
      | Error _ -> true
      | Ok () -> false)
     &&
     match Network_proxy.get_config () with
     | Some p -> p.Network_proxy.port = 7890
     | None -> false);
  ignore (Network_proxy.set_url "");
  check "proxy clear" (Network_proxy.get_config () = None);
  let proxy_port, get_requests, stop_proxy =
    start_test_http_proxy ~require_auth:true ()
  in
  check "proxy plain set"
    (match
       Network_proxy.set_url
         (Printf.sprintf "http://user:pass@127.0.0.1:%d" proxy_port)
     with
     | Ok () -> true
     | Error _ -> false);
  (match
     Http_client.request ~method_:"GET"
       ~url:"http://example.invalid/test?a=1" ~headers:[] ~body:None
       ~timeout_ms:5000
   with
   | Ok (status, body) ->
       check "proxy plain http status" (status = 200);
       check "proxy plain http body" (body = "proxied-plain");
       let reqs = get_requests () in
       let req = match reqs with x :: _ -> x | [] -> "" in
       check "proxy plain absolute uri"
         (contains_sub req "GET http://example.invalid/test?a=1 HTTP/1.1");
       check "proxy plain auth header"
         (contains_sub (String.lowercase_ascii req)
            "proxy-authorization: basic dxnlcjpwyxnz")
   | Error msg -> check ("proxy plain http: " ^ msg) false);
  stop_proxy ();
  ignore (Network_proxy.set_url "")

let test_classroom_relay () =
  let module P = Classroom_protocol in
  let module S = Classroom_session in
  let base =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "lab_classroom_relay_test_%d" (Unix.getpid ()))
  in
  let rec rm_rf p =
    if Sys.file_exists p then begin
      if Sys.is_directory p then begin
        Array.iter (fun n -> rm_rf (Filename.concat p n)) (Sys.readdir p);
        (try Unix.rmdir p with _ -> ())
      end else (try Sys.remove p with _ -> ())
    end
  in
  let read_text p =
    let ic = open_in_bin p in
    Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
      really_input_string ic (in_channel_length ic))
  in
  let wait_until pred timeout =
    let deadline = Unix.gettimeofday () +. timeout in
    let rec loop () =
      if pred () then true
      else if Unix.gettimeofday () >= deadline then false
      else (Unix.sleepf 0.05; loop ())
    in
    loop ()
  in
  let free_port () =
    let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    let port =
      match Unix.getsockname s with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close s;
    port
  in
  let wait_tcp port timeout =
    let deadline = Unix.gettimeofday () +. timeout in
    let rec loop () =
      if Unix.gettimeofday () >= deadline then false
      else
        let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
        let ok =
          try
            Unix.connect s (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
            true
          with _ -> false
        in
        (try Unix.close s with _ -> ());
        if ok then true else (Unix.sleepf 0.05; loop ())
    in
    loop ()
  in
  rm_rf base;
  (try Unix.mkdir base 0o755 with _ -> ());
  (* RFC 6455 握手 accept key 向量 *)
  eq_str "classroom ws accept key rfc vector"
    (Ws_client.websocket_accept_key "dGhlIHNhbXBsZSBub25jZQ==")
    "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=";
  let python_probe = Filename.concat base "python_exe.txt" in
  ignore (Sys.command
    (Printf.sprintf
       "python -c \"import sys; print(sys.executable)\" > \"%s\" 2>nul"
       python_probe));
  let python_exe =
    if Sys.file_exists python_probe then
      let s = String.trim (read_text python_probe) in
      if s = "" then "python" else s
    else "python"
  in
  let port = free_port () in
  let log_path = Filename.concat base "relay.log" in
  let pid_path = Filename.concat base "relay.pid" in
  let log_fd =
    Unix.openfile log_path [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o644
  in
  let argv =
    [| python_exe; "tools/classroom-relay.py";
       "--host"; "127.0.0.1"; "--port"; string_of_int port;
       "--pid-file"; pid_path |]
  in
  let pid =
    Unix.create_process python_exe argv Unix.stdin log_fd log_fd
  in
  Unix.close log_fd;
  check "classroom relay process started" (wait_tcp port 5.0);
  let relay_pid =
    if Sys.file_exists pid_path then
      int_of_string_opt (String.trim (read_text pid_path))
    else None
  in
  let url = Printf.sprintf "ws://127.0.0.1:%d/ws" port in
  check "classroom relay http health fetch"
    (match
       Http_client.fetch
         ~url:(Printf.sprintf "http://127.0.0.1:%d/health" port)
         ~timeout_ms:5000
     with
     | Ok body ->
         contains_sub body "\"status\": \"ok\""
         && contains_sub body "\"students\":"
         && contains_sub body "\"connections\":"
     | Error msg ->
         check ("classroom relay http health fetch: " ^ msg) false;
         false);
  let book =
    { P.bi_hash = "relayhash"; bi_title = "Relay Book"; bi_author = "Author" }
  in
  let hl =
    { P.hl_chapter = 1; hl_start = 5; hl_end = 15;
      hl_color = "#FFE066"; hl_style = "highlight" }
  in
  check "classroom ws url parse ws/wss defaults"
    (match Ws_client.parse_url "ws://relay.example.com/ws",
           Ws_client.parse_url "wss://relay.example.com/chat" with
     | Ok a, Ok b ->
         a.Ws_client.pu_port = 80 && not a.Ws_client.pu_secure
         && b.Ws_client.pu_port = 443 && b.Ws_client.pu_secure
         && b.Ws_client.pu_path = "/chat"
     | _ -> false);
  check "classroom relay rejects bad url"
    (match S.join_student_relay ~name:"X" ~url:"http://127.0.0.1:1/ws"
             ~room:"ABCDEF" ~book with
     | Error _ -> true
     | Ok _ -> false);
  check "classroom relay rejects bad url"
    (match S.create_teacher_relay ~name:"T" ~relay_url:"http://x"
             ~book with
     | Error _ -> true
     | Ok _ -> false);
  (match S.create_teacher_relay ~name:"RelayTeacher"
           ~relay_url:url ~book with
   | Error msg -> check ("classroom relay teacher create: " ^ msg) false
   | Ok teacher ->
       check "classroom relay teacher connected"
         (wait_until (fun () ->
            (S.snapshot teacher).S.snap_status = S.Connected) 5.0);
       let ts = S.snapshot teacher in
       check "classroom relay transport in snapshot"
         (ts.S.snap_transport = S.Relay_ws && ts.S.snap_relay_url = url);
       let room = ts.S.snap_room in
       S.publish_beacon teacher ~page:7 ~total_pages:12 ~book ~highlights:[hl];
       let join name =
         match S.join_student_relay ~name ~url ~room ~book with
         | Ok st -> st
         | Error msg -> failwith ("relay join failed: " ^ msg)
       in
       let s1 = join "Alice" in
       let s2 = join "Bob" in
       check "classroom relay students connected"
         (wait_until (fun () ->
            let ts = S.snapshot teacher in
            let s1s = S.snapshot s1 in
            let s2s = S.snapshot s2 in
            ts.S.snap_status = S.Connected
            && List.length ts.S.snap_members = 2
            && s1s.S.snap_status = S.Connected
            && s2s.S.snap_status = S.Connected)
            8.0);
       check "classroom relay beacon delivered"
         (wait_until (fun () ->
            let s1s = S.snapshot s1 in
            s1s.S.snap_page = 7
            && List.length s1s.S.snap_highlights = 1)
            5.0);
       check "classroom relay teacher chat send"
         (S.add_chat teacher ~page:7 "relay broadcast");
       check "classroom relay student receives teacher chat"
         (wait_until (fun () ->
            List.exists (fun (c : P.chat_message) ->
              c.P.c_text = "relay broadcast") (S.snapshot s1).S.snap_chat)
            5.0);
       check "classroom relay student chat send"
         (S.add_chat s1 ~page:7 "relay hello");
       check "classroom relay teacher receives student chat"
         (wait_until (fun () ->
            List.exists (fun (c : P.chat_message) ->
              c.P.c_text = "relay hello") (S.snapshot teacher).S.snap_chat)
            5.0);
       check "classroom relay other student receives chat"
         (wait_until (fun () ->
            List.exists (fun (c : P.chat_message) ->
              c.P.c_text = "relay hello") (S.snapshot s2).S.snap_chat)
            5.0);
       check "classroom relay student raises hand"
         (S.set_hand_raised s1 true);
       check "classroom relay hand delivered"
         (wait_until (fun () ->
            List.exists (fun (h : P.hand) ->
              h.P.hand_student_name = "Alice")
              (S.snapshot teacher).S.snap_hands)
            5.0);
       (* WSS 音频降级：中继未启用 UDP 时通过 WebSocket 二进制帧传输 *)
       let expected_codec =
         if Opus_codec.available () then "opus" else "pcmu"
       in
       check "classroom relay voice codec negotiated"
         (wait_until (fun () ->
            (S.snapshot teacher).S.snap_audio.P.ause_codec = expected_codec
            && (S.snapshot s1).S.snap_audio.P.ause_codec = expected_codec
            && (S.snapshot s2).S.snap_audio.P.ause_codec = expected_codec)
            5.0);
       check "classroom relay voice available wss only"
         ((S.snapshot teacher).S.snap_audio_available
          && (S.snapshot s1).S.snap_audio_available
          && (S.snapshot teacher).S.snap_audio_transport = "wss"
          && (S.snapshot s1).S.snap_audio_transport = "wss");
       check "classroom relay voice enable wss"
         (S.set_audio_enabled teacher true);
       check "classroom relay voice key delivered"
         (wait_until (fun () ->
            (S.snapshot teacher).S.snap_audio_key_ready
            && (S.snapshot teacher).S.snap_audio.P.ause_encrypted
            && (S.snapshot s1).S.snap_audio_key_ready
            && (S.snapshot s2).S.snap_audio_key_ready) 5.0);
       check "classroom relay voice state wss delivered"
         (wait_until (fun () ->
            (S.snapshot s1).S.snap_audio.P.ause_enabled
            && (S.snapshot s2).S.snap_audio.P.ause_enabled) 5.0);
       ignore (S.set_teacher_muted teacher false);
       let payload_w = String.make 160 (Char.chr 0xcc) in
       let s1_frames = ref [] in
       let s2_frames = ref [] in
       let deadline = Unix.gettimeofday () +. 3.0 in
       let last_send = ref 0.0 in
       while Unix.gettimeofday () < deadline
             && not (!s1_frames <> [] && !s2_frames <> []) do
         let now = Unix.gettimeofday () in
         if now -. !last_send > 0.15 then begin
           last_send := now;
           ignore (S.send_audio_frame teacher payload_w)
         end;
         s1_frames := !s1_frames @ S.poll_audio_frames s1;
         s2_frames := !s2_frames @ S.poll_audio_frames s2;
         ignore (S.poll_audio_frames teacher);
         Unix.sleepf 0.03
       done;
       check "classroom relay wss voice delivered to s1"
         (List.exists (fun (fr : Classroom_audio.frame) ->
            fr.Classroom_audio.af_speaker = "teacher"
            && fr.Classroom_audio.af_payload = payload_w) !s1_frames);
       check "classroom relay wss voice delivered to s2"
         (List.exists (fun (fr : Classroom_audio.frame) ->
            fr.Classroom_audio.af_speaker = "teacher"
            && fr.Classroom_audio.af_payload = payload_w) !s2_frames);
       (* 继续验证 Opus 帧 codec 字段经加密 WSS 转发后保持不变 *)
       ignore (S.poll_audio_frames s1);
       ignore (S.poll_audio_frames s2);
       ignore (S.poll_audio_frames teacher);
       let opus_pkt = String.make 40 'O' in
       let got_opus = ref false in
       let deadline_opus = Unix.gettimeofday () +. 3.0 in
       let last_send_opus = ref 0.0 in
       while Unix.gettimeofday () < deadline_opus && not !got_opus do
         let now = Unix.gettimeofday () in
         if now -. !last_send_opus > 0.15 then begin
           last_send_opus := now;
           ignore
             (S.send_audio_packet teacher
                ~codec_id:Classroom_audio.codec_opus opus_pkt)
         end;
         List.iter (fun (fr : Classroom_audio.frame) ->
           if fr.Classroom_audio.af_speaker = "teacher"
              && fr.Classroom_audio.af_codec = Classroom_audio.codec_opus
              && fr.Classroom_audio.af_payload = opus_pkt
           then got_opus := true) (S.poll_audio_frames s1);
         ignore (S.poll_audio_frames s2);
         Unix.sleepf 0.03
       done;
       check "classroom relay opus frame codec preserved" !got_opus;
       ignore (S.poll_audio_frames teacher);
       ignore (S.poll_audio_frames s1);
       ignore (S.poll_audio_frames s2);
       (* 伪造 token 的 WSS 二进制音频帧应被中继丢弃 *)
       (match Ws_client.connect ~url ~timeout:3.0 () with
        | Error _ -> check "classroom relay wss forged connect" false
        | Ok c ->
            ignore
              (Ws_client.send_text c
                 (Yojson.Basic.to_string (`Assoc [
                   ("type", `String "relay_join");
                   ("role", `String "student");
                   ("room", `String room);
                   ("name", `String "Attacker");
                   ("student_id", `String "attacker");
                 ])));
            ignore (Ws_client.recv_text ~timeout:2.0 c);
            let forged : Classroom_audio.frame = {
              af_codec = Classroom_audio.codec_pcmu;
              af_flags = 0;
              af_seq = 1;
              af_ts_ms = 1000;
              af_token = "ffffffffffffffff";
              af_speaker = "attacker";
              af_payload = String.make 160 '\001';
            } in
            (match Classroom_audio.encode_frame forged with
             | Some raw -> ignore (Ws_client.send_binary c raw)
             | None -> ());
            Unix.sleepf 0.25;
            check "classroom relay wss forged token rejected"
              (S.poll_audio_frames teacher = []
               && S.poll_audio_frames s1 = []
               && S.poll_audio_frames s2 = []);
            Ws_client.close c);
       S.leave_session s1;
       check "classroom relay teacher sees student leave"
         (wait_until (fun () ->
            List.length (S.snapshot teacher).S.snap_members = 1) 5.0);
       S.leave_session s2;
       S.leave_session teacher;
       Unix.sleepf 0.3);
  (match relay_pid with
   | Some rpid when Sys.os_type = "Win32" ->
       ignore (Sys.command
         (Printf.sprintf "taskkill /F /PID %d >nul 2>nul" rpid))
   | Some rpid -> (try Unix.kill rpid Sys.sigterm with _ -> ())
   | None -> (try Unix.kill pid Sys.sigterm with _ -> ()));
  let wait_deadline = Unix.gettimeofday () +. 3.0 in
  let rec wait_child () =
    try
      match Unix.waitpid [Unix.WNOHANG] pid with
      | (0, _) ->
          if Unix.gettimeofday () < wait_deadline then begin
            Unix.sleepf 0.05;
            wait_child ()
          end
      | _ -> ()
    with _ -> ()
  in
  wait_child ();
  let relay_log =
    if Sys.file_exists log_path then read_text log_path else ""
  in
  check "classroom relay logs metadata only"
    (contains_sub relay_log "created by"
     && not (contains_sub relay_log "relay broadcast")
     && not (contains_sub relay_log "relay hello"));
  (* 中继加固：每 IP 连接数/建房数与频率限制、消息大小上限、空闲超时 *)
  let port2 = free_port () in
  let log_path2 = Filename.concat base "relay2.log" in
  let pid_path2 = Filename.concat base "relay2.pid" in
  let log_fd2 =
    Unix.openfile log_path2 [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o644
  in
  let argv2 =
    [| python_exe; "tools/classroom-relay.py";
       "--host"; "127.0.0.1"; "--port"; string_of_int port2;
       "--pid-file"; pid_path2; "--quiet";
       "--max-conn-per-ip"; "4";
       "--max-rooms-per-ip"; "1";
       "--room-create-limit"; "1";
       "--idle-timeout"; "2";
       "--max-msg-bytes"; "2048" |]
  in
  let pid2 =
    Unix.create_process python_exe argv2 Unix.stdin log_fd2 log_fd2
  in
  Unix.close log_fd2;
  check "classroom relay hardening started" (wait_tcp port2 5.0);
  Unix.sleepf 0.3;
  let relay2_pid =
    if Sys.file_exists pid_path2 then
      int_of_string_opt (String.trim (read_text pid_path2))
    else None
  in
  let url2 = Printf.sprintf "ws://127.0.0.1:%d/ws" port2 in
  let join_json role room =
    Yojson.Basic.to_string (`Assoc [
      ("type", `String "relay_join");
      ("role", `String role);
      ("room", `String room);
      ("name", `String "T");
    ])
  in
  let ws_connect2 () =
    match Ws_client.connect ~url:url2 ~timeout:3.0 () with
    | Ok c -> Some c
    | Error _ -> None
  in
  let ws_reply c =
    match Ws_client.recv_text ~timeout:3.0 c with
    | Ws_client.Message s -> s
    | Ws_client.Timeout -> ""
    | Ws_client.Closed -> "CLOSED"
    | Ws_client.Ws_error e -> "ERR:" ^ e
  in
  (match ws_connect2 () with
   | None -> check "classroom relay hardening ws connect" false
   | Some c1 ->
       check "classroom relay hardening teacher join"
         (Ws_client.send_text c1 (join_json "teacher" "AAAAAA")
          && contains_sub (ws_reply c1) "relay_ok");
       (match ws_connect2 () with
        | None -> check "classroom relay hardening second connect" false
        | Some c2 ->
            let reply =
              if Ws_client.send_text c2 (join_json "teacher" "BBBBBB")
              then ws_reply c2 else ""
            in
            check "classroom relay per-ip room limit"
              (contains_sub reply "relay_error"
               && contains_sub reply "too many rooms");
            Ws_client.close c2);
       Ws_client.close c1;
       let health_url =
         Printf.sprintf "http://127.0.0.1:%d/health" port2
       in
       let rooms_zero () =
         match Http_client.fetch ~url:health_url ~timeout_ms:1000 with
         | Ok body -> contains_sub body "\"rooms\": 0"
         | Error _ -> false
       in
       ignore (wait_until rooms_zero 3.0);
       (match ws_connect2 () with
        | None -> check "classroom relay hardening third connect" false
        | Some c3 ->
            let reply =
              if Ws_client.send_text c3 (join_json "teacher" "CCCCCC")
              then ws_reply c3 else ""
            in
            check "classroom relay room creation rate limit"
              (contains_sub reply "relay_error"
               && contains_sub reply "rate limited");
            Ws_client.close c3));
  (match ws_connect2 () with
   | None -> check "classroom relay hardening oversize connect" false
   | Some c4 ->
       let huge = join_json "teacher" "DDDDDD" ^ String.make 3000 ' ' in
       check "classroom relay hardening oversize send"
         (Ws_client.send_text c4 huge);
       let reply = ws_reply c4 in
       check "classroom relay oversize message rejected"
         (reply = "CLOSED"
          || (String.length reply >= 4
              && String.sub reply 0 4 = "ERR:"));
       Ws_client.close c4);
  Unix.sleepf 0.3;
  let open_raw () =
    let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    (try Unix.connect s (Unix.ADDR_INET (Unix.inet_addr_loopback, port2))
     with _ -> ());
    s
  in
  let raw_closed s timeout =
    let deadline = Unix.gettimeofday () +. timeout in
    let rec loop () =
      let remain = deadline -. Unix.gettimeofday () in
      if remain <= 0.0 then false
      else
        let r, _, _ = Unix.select [s] [] [] remain in
        if r = [] then false
        else
          try
            let n = Unix.recv s (Bytes.create 256) 0 256 [] in
            if n = 0 then true else loop ()
          with _ -> true
    in
    loop ()
  in
  let raws = List.init 4 (fun _ -> open_raw ()) in
  Unix.sleepf 0.2;
  let extra = open_raw () in
  check "classroom relay per-ip connection limit" (raw_closed extra 1.5);
  List.iter (fun s -> (try Unix.close s with _ -> ())) (extra :: raws);
  Unix.sleepf 0.3;
  let idle_sock = open_raw () in
  check "classroom relay idle timeout" (raw_closed idle_sock 4.0);
  (try Unix.close idle_sock with _ -> ());
  (match relay2_pid with
   | Some rpid when Sys.os_type = "Win32" ->
       ignore (Sys.command
         (Printf.sprintf "taskkill /F /PID %d >nul 2>nul" rpid))
   | Some rpid -> (try Unix.kill rpid Sys.sigterm with _ -> ())
   | None -> (try Unix.kill pid2 Sys.sigterm with _ -> ()));
  let wait_deadline2 = Unix.gettimeofday () +. 3.0 in
  let rec wait_child2 () =
    try
      match Unix.waitpid [Unix.WNOHANG] pid2 with
      | (0, _) ->
          if Unix.gettimeofday () < wait_deadline2 then begin
            Unix.sleepf 0.05;
            wait_child2 ()
          end
      | _ -> ()
    with _ -> ()
  in
  wait_child2 ();
  rm_rf base

let test_classroom_relay_tls () =
  let module S = Classroom_session in
  let module P = Classroom_protocol in
  let base =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "lab_classroom_relay_tls_test_%d" (Unix.getpid ()))
  in
  let rec rm_rf p =
    if Sys.file_exists p then begin
      if Sys.is_directory p then begin
        Array.iter (fun n -> rm_rf (Filename.concat p n)) (Sys.readdir p);
        (try Unix.rmdir p with _ -> ())
      end else (try Sys.remove p with _ -> ())
    end
  in
  let read_text p =
    let ic = open_in_bin p in
    Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
      really_input_string ic (in_channel_length ic))
  in
  let write_text p s =
    let oc = open_out_bin p in
    Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () ->
      output_string oc s)
  in
  let wait_until pred timeout =
    let deadline = Unix.gettimeofday () +. timeout in
    let rec loop () =
      if pred () then true
      else if Unix.gettimeofday () >= deadline then false
      else (Unix.sleepf 0.05; loop ())
    in
    loop ()
  in
  let free_port () =
    let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    let port =
      match Unix.getsockname s with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close s;
    port
  in
  let wait_tcp port timeout =
    let deadline = Unix.gettimeofday () +. timeout in
    let rec loop () =
      if Unix.gettimeofday () >= deadline then false
      else
        let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
        let ok =
          try
            Unix.connect s (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
            true
          with _ -> false
        in
        (try Unix.close s with _ -> ());
        if ok then true else (Unix.sleepf 0.05; loop ())
    in
    loop ()
  in
  let python_probe = Filename.concat base "python_exe.txt" in
  rm_rf base;
  (try Unix.mkdir base 0o755 with _ -> ());
  ignore (Sys.command
    (Printf.sprintf
       "python -c \"import sys; print(sys.executable)\" > \"%s\" 2>nul"
       python_probe));
  let python_exe =
    if Sys.file_exists python_probe then
      let s = String.trim (read_text python_probe) in
      if s = "" then "python" else s
    else "python"
  in
  let cert_res =
    try
      Tls_support.ensure_rng ();
      let open X509 in
      let dn cn =
        [ Distinguished_name.Relative_distinguished_name.singleton
            (Distinguished_name.CN cn) ]
      in
      let now = Ptime_clock.now () in
      let valid_until =
        match Ptime.add_span now (Ptime.Span.of_int_s (86400 * 365)) with
        | Some t -> t
        | None -> failwith "certificate validity overflow"
      in
      let err_pp = Format.asprintf "%a" X509.Validation.pp_signature_error in
      let ca_key = Private_key.generate `P256 in
      let ca_dn = dn "LearningABook Test CA" in
      let ca_ext =
        Extension.(
          empty
          |> add Basic_constraints (true, (true, None))
          |> add Key_usage (true, [`Key_cert_sign; `CRL_sign])
          |> add Subject_key_id
               (false, Public_key.id (Private_key.public ca_key)))
      in
      let ca_csr =
        match Signing_request.create ca_dn ca_key with
        | Ok csr -> csr
        | Error (`Msg m) -> failwith ("ca csr: " ^ m)
      in
      let ca_cert =
        match
          Signing_request.sign ca_csr ~valid_from:now
            ~valid_until ~extensions:ca_ext ca_key ca_dn
        with
        | Ok c -> c
        | Error e -> failwith ("ca sign: " ^ err_pp e)
      in
      let server_key = Private_key.generate `P256 in
      let server_dn = dn "localhost" in
      let server_csr =
        match Signing_request.create server_dn server_key with
        | Ok csr -> csr
        | Error (`Msg m) -> failwith ("server csr: " ^ m)
      in
      let server_ext =
        Extension.(
          empty
          |> add Subject_alt_name
               (false,
                General_name.singleton General_name.DNS ["localhost"])
          |> add Ext_key_usage (false, [`Server_auth])
          |> add Key_usage (false, [`Digital_signature]))
      in
      let server_cert =
        match
          Signing_request.sign server_csr ~valid_from:now
            ~valid_until ~extensions:server_ext ca_key ca_dn
        with
        | Ok c -> c
        | Error e -> failwith ("server sign: " ^ err_pp e)
      in
      let ca_pem = Filename.concat base "ca.pem" in
      let cert_pem = Filename.concat base "server.pem" in
      let key_pem = Filename.concat base "server.key" in
      write_text ca_pem (Certificate.encode_pem ca_cert);
      write_text cert_pem (Certificate.encode_pem server_cert);
      write_text key_pem (Private_key.encode_pem server_key);
      Ok (ca_pem, cert_pem, key_pem)
    with exn -> Error (Printexc.to_string exn)
  in
  match cert_res with
  | Error msg -> check ("classroom tls test certs: " ^ msg) false
  | Ok (ca_pem, cert_pem, key_pem) ->
      check "classroom tls bundled ca bundle found"
        (Option.is_some (Tls_support.find_bundled_ca_bundle ()));
      check "classroom tls custom ca validated"
        (match Tls_support.validate_ca_file ca_pem with
         | Ok () -> true
         | Error _ -> false);
      Tls_support.set_custom_ca_file (Some ca_pem);
      check "classroom tls custom ca authenticator"
        (match Tls_support.client_authenticator () with
         | Ok _ -> true
         | Error _ -> false);
      let port = free_port () in
      let log_path = Filename.concat base "relay.log" in
      let pid_path = Filename.concat base "relay.pid" in
      let log_fd =
        Unix.openfile log_path [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC]
          0o644
      in
      let argv =
        [| python_exe; "tools/classroom-relay.py";
           "--host"; "127.0.0.1"; "--port"; string_of_int port;
           "--cert"; cert_pem; "--key"; key_pem;
           "--pid-file"; pid_path; "--quiet" |]
      in
      let pid =
        Unix.create_process python_exe argv Unix.stdin log_fd log_fd
      in
      Unix.close log_fd;
      let relay_pid =
        if wait_until (fun () -> Sys.file_exists pid_path) 3.0 then
          int_of_string_opt (String.trim (read_text pid_path))
        else None
      in
      let started = wait_tcp port 5.0 in
      check "classroom tls relay process started" started;
      check "classroom tls https health fetch"
        (if not started then false
         else
           match
             Http_client.fetch
               ~url:(Printf.sprintf "https://localhost:%d/health" port)
               ~timeout_ms:5000
           with
           | Ok body -> contains_sub body "\"status\": \"ok\""
           | Error msg ->
               check ("classroom tls https health fetch: " ^ msg) false;
               false);
      let url = Printf.sprintf "wss://localhost:%d/ws" port in
      let proxy_port, get_proxy_requests, stop_proxy =
        start_test_http_proxy ~require_auth:true ()
      in
      ignore
        (Network_proxy.set_url
           (Printf.sprintf "http://user:pass@127.0.0.1:%d" proxy_port));
      check "classroom tls https through http proxy"
        (if not started then false
         else
           match
             Http_client.fetch
               ~url:(Printf.sprintf "https://localhost:%d/health" port)
               ~timeout_ms:5000
           with
           | Ok body ->
               let reqs = get_proxy_requests () in
               let req = match reqs with x :: _ -> x | [] -> "" in
               contains_sub body "\"status\": \"ok\""
               && contains_sub req
                    (Printf.sprintf "CONNECT localhost:%d HTTP/1.1" port)
               && contains_sub (String.lowercase_ascii req)
                    "proxy-authorization: basic dxnlcjpwyxnz"
           | Error msg ->
               check ("classroom tls https through http proxy: " ^ msg) false;
               false);
      ignore (Network_proxy.set_url "");
      stop_proxy ();
      let book =
        { P.bi_hash = "tlshash"; bi_title = "TLS Book"; bi_author = "Author" }
      in
      if started then begin
        match S.create_teacher_relay ~name:"TlsTeacher"
                ~relay_url:url ~book with
        | Error msg ->
            check ("classroom tls teacher create: " ^ msg) false
        | Ok teacher ->
            check "classroom tls teacher connected"
              (wait_until (fun () ->
                 (S.snapshot teacher).S.snap_status = S.Connected) 10.0);
            let ts = S.snapshot teacher in
            let room = ts.S.snap_room in
            S.publish_beacon teacher ~page:3 ~total_pages:9 ~book
              ~highlights:[];
            S.join_student_relay ~name:"TlsStudent" ~url ~room ~book
            |> (function
                 | Error msg ->
                     check ("classroom tls student join: " ^ msg) false
                 | Ok student ->
                     check "classroom tls student connected"
                       (wait_until (fun () ->
                          let ss = S.snapshot student in
                          let t2 = S.snapshot teacher in
                          ss.S.snap_status = S.Connected
                          && t2.S.snap_status = S.Connected
                          && List.length t2.S.snap_members = 1) 10.0);
                     check "classroom tls beacon delivered"
                       (wait_until (fun () ->
                          (S.snapshot student).S.snap_page = 3) 5.0);
                     check "classroom tls chat send"
                       (S.add_chat teacher ~page:3 "tls hello");
                     check "classroom tls student receives chat"
                       (wait_until (fun () ->
                          List.exists (fun (c : P.chat_message) ->
                            c.P.c_text = "tls hello")
                            (S.snapshot student).S.snap_chat) 5.0);
                     S.leave_session student;
                     check "classroom tls teacher sees leave"
                       (wait_until (fun () ->
                          List.length (S.snapshot teacher).S.snap_members = 0)
                          5.0));
            S.leave_session teacher;
            Unix.sleepf 0.3
      end;
      (match relay_pid with
       | Some rpid when Sys.os_type = "Win32" ->
           ignore (Sys.command
             (Printf.sprintf "taskkill /F /PID %d >nul 2>nul" rpid))
       | Some rpid -> (try Unix.kill rpid Sys.sigterm with _ -> ())
       | None -> (try Unix.kill pid Sys.sigterm with _ -> ()));
      let wait_deadline = Unix.gettimeofday () +. 3.0 in
      let rec wait_child () =
        try
          match Unix.waitpid [Unix.WNOHANG] pid with
          | (0, _) ->
              if Unix.gettimeofday () < wait_deadline then begin
                Unix.sleepf 0.05;
                wait_child ()
              end
          | _ -> ()
        with _ -> ()
      in
      wait_child ();
      Tls_support.set_custom_ca_file None;
      rm_rf base

let test_plugin_market () =
  let base =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "lab_market_test_%d" (Unix.getpid ()))
  in
  let rec rm_rf p =
    if Sys.file_exists p then begin
      if Sys.is_directory p then begin
        Array.iter (fun n -> rm_rf (Filename.concat p n)) (Sys.readdir p);
        (try Unix.rmdir p with _ -> ())
      end else (try Sys.remove p with _ -> ())
    end
  in
  let rec mkdir_p p =
    if Sys.file_exists p then ()
    else begin
      mkdir_p (Filename.dirname p);
      (try Unix.mkdir p 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
    end
  in
  let write_file p s =
    let oc = open_out_bin p in
    output_string oc s;
    close_out oc
  in
  rm_rf base;
  mkdir_p base;
  let zip_path = Filename.concat base "pkg.zip" in
  let z = Zip.open_out zip_path in
  Zip.add_entry "hello" z "manifest.json";
  Zip.close_out z;
  let sha = Sha256.digest_file_hex zip_path in
  let index_path = Filename.concat base "index.json" in
  let index_json =
    Yojson.Basic.to_string
      (`Assoc [
        ("version", `Int 1);
        ("plugins", `List [
          `Assoc [
            ("id", `String "mkttest");
            ("name", `String "Market Test");
            ("version", `String "1.0.0");
            ("description", `String "Market test plugin");
            ("author", `String "Tester");
            ("api_version", `Int 1);
            ("min_app_version", `String "1.0.0.0");
            ("download_url", `String "pkg.zip");
            ("sha256", `String sha);
            ("size", `Int 1);
            ("category", `String "text-tools");
            ("tags", `List [`String "selection"; `String "stats"]);
            ("rating", `Float 4.5);
            ("downloads", `Int 123);
            ("changelog", `String "Fixes");
            ("signed", `Bool true);
            ("signer_public_key", `String (String.make 64 'a'));
          ];
          `Assoc [
            ("id", `String "badsha");
            ("name", `String "Bad Sha");
            ("version", `String "1.0.0");
            ("api_version", `Int 1);
            ("download_url", `String "x.zip");
            ("sha256", `String "zz");
          ];
          `Assoc [
            ("id", `String "newapp");
            ("name", `String "New App");
            ("version", `String "2.0.0");
            ("api_version", `Int 1);
            ("min_app_version", `String "9.9.9.9");
            ("download_url", `String "pkg.zip");
            ("sha256", `String sha);
          ];
        ]);
      ])
  in
  write_file index_path index_json;
  (match Plugin_market.fetch_index ~url:index_path ~timeout_ms:5000 with
   | Error msg -> check ("market fetch_index ok: " ^ msg) false
   | Ok entries ->
       eq_int "market entries count" (List.length entries) 2;
       (match List.find_opt (fun (e : Plugin_market.entry) ->
                  e.Plugin_market.e_id = "mkttest") entries with
        | Some e ->
            eq_str "market entry name" e.Plugin_market.e_name "Market Test";
            check "market entry download url resolved"
              (contains_sub e.Plugin_market.e_download_url "pkg.zip");
            check "market entry compatible"
              (Plugin_market.entry_compatible ~app_version:"1.2.0.0" e);
            eq_str "market entry category" e.Plugin_market.e_category "text-tools";
            check "market entry tags"
              (e.Plugin_market.e_tags = ["selection"; "stats"]);
            check "market entry rating"
              (abs_float (e.Plugin_market.e_rating -. 4.5) < 0.001
               && e.Plugin_market.e_downloads = 123);
            check "market entry signed"
              (e.Plugin_market.e_signed
               && e.Plugin_market.e_signer = Some (String.make 64 'a'));
            (match Plugin_market.download_package
                     ~url:e.Plugin_market.e_download_url ~timeout_ms:5000
                     ~expected_sha256:e.Plugin_market.e_sha256 with
             | Ok tmp ->
                 check "market download file exists" (Sys.file_exists tmp);
                 eq_str "market download sha"
                   (Sha256.digest_file_hex tmp) sha;
                 (try Sys.remove tmp with _ -> ())
             | Error msg -> check ("market download ok: " ^ msg) false);
            (match Plugin_market.download_package
                     ~url:e.Plugin_market.e_download_url ~timeout_ms:5000
                     ~expected_sha256:(String.make 64 '0') with
             | Error msg ->
                 check "market download rejects bad sha"
                   (contains_sub msg "sha256 mismatch")
             | Ok tmp ->
                 (try Sys.remove tmp with _ -> ());
                 check "market download rejects bad sha" false)
        | None -> check "market entry found" false);
       (match List.find_opt (fun (e : Plugin_market.entry) ->
                  e.Plugin_market.e_id = "newapp") entries with
        | Some e ->
            check "market entry incompatible version"
              (not (Plugin_market.entry_compatible
                      ~app_version:"1.2.0.0" e))
        | None -> check "market incompatible entry found" false));
  (match Plugin_market.parse_index ~base_url:index_path "not json" with
   | Error _ -> check "market invalid json rejected" true
   | Ok _ -> check "market invalid json rejected" false);
  rm_rf base

let test_classroom_relay_audio () =
  let module P = Classroom_protocol in
  let module S = Classroom_session in
  let module A = Classroom_audio in
  let base =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "lab_classroom_relay_audio_test_%d" (Unix.getpid ()))
  in
  let rec rm_rf p =
    if Sys.file_exists p then begin
      if Sys.is_directory p then begin
        Array.iter (fun n -> rm_rf (Filename.concat p n)) (Sys.readdir p);
        (try Unix.rmdir p with _ -> ())
      end else (try Sys.remove p with _ -> ())
    end
  in
  let read_text p =
    let ic = open_in_bin p in
    Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
      really_input_string ic (in_channel_length ic))
  in
  let wait_until pred timeout =
    let deadline = Unix.gettimeofday () +. timeout in
    let rec loop () =
      if pred () then true
      else if Unix.gettimeofday () >= deadline then false
      else (Unix.sleepf 0.05; loop ())
    in
    loop ()
  in
  let free_tcp_port () =
    let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    let port =
      match Unix.getsockname s with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close s;
    port
  in
  let free_udp_port () =
    let s = Unix.socket Unix.PF_INET Unix.SOCK_DGRAM 0 in
    Unix.bind s (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
    let port =
      match Unix.getsockname s with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> 0
    in
    Unix.close s;
    port
  in
  let wait_tcp port timeout =
    let deadline = Unix.gettimeofday () +. timeout in
    let rec loop () =
      if Unix.gettimeofday () >= deadline then false
      else
        let s = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
        let ok =
          try
            Unix.connect s (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
            true
          with _ -> false
        in
        (try Unix.close s with _ -> ());
        if ok then true else (Unix.sleepf 0.05; loop ())
    in
    loop ()
  in
  rm_rf base;
  (try Unix.mkdir base 0o755 with _ -> ());
  let python_probe = Filename.concat base "python_exe.txt" in
  ignore (Sys.command
    (Printf.sprintf
       "python -c \"import sys; print(sys.executable)\" > \"%s\" 2>nul"
       python_probe));
  let python_exe =
    if Sys.file_exists python_probe then
      let s = String.trim (read_text python_probe) in
      if s = "" then "python" else s
    else "python"
  in
  let port = free_tcp_port () in
  let udp_port = free_udp_port () in
  let log_path = Filename.concat base "relay.log" in
  let pid_path = Filename.concat base "relay.pid" in
  let log_fd =
    Unix.openfile log_path [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o644
  in
  let argv =
    [| python_exe; "tools/classroom-relay.py";
       "--host"; "127.0.0.1"; "--port"; string_of_int port;
       "--audio-host"; "127.0.0.1"; "--audio-port"; string_of_int udp_port;
       "--pid-file"; pid_path; "--quiet" |]
  in
  let pid =
    Unix.create_process python_exe argv Unix.stdin log_fd log_fd
  in
  Unix.close log_fd;
  check "relay audio process started" (wait_tcp port 5.0);
  let relay_pid =
    if Sys.file_exists pid_path then
      int_of_string_opt (String.trim (read_text pid_path))
    else None
  in
  let url = Printf.sprintf "ws://127.0.0.1:%d/ws" port in
  let book =
    { P.bi_hash = "relayaudiohash"; bi_title = "Voice Book";
      bi_author = "Author" }
  in
  let payload_a = String.make 160 (Char.chr 0xaa) in
  let payload_b = String.make 160 (Char.chr 0xbb) in
  (match S.create_teacher_relay ~name:"RelayTeacher" ~relay_url:url ~book with
   | Error msg -> check ("relay audio teacher create: " ^ msg) false
   | Ok teacher ->
       check "relay audio teacher connected"
         (wait_until (fun () ->
            let ts = S.snapshot teacher in
            ts.S.snap_status = S.Connected && ts.S.snap_audio_available)
            5.0);
       let room = (S.snapshot teacher).S.snap_room in
       let join name =
         match S.join_student_relay ~name ~url ~room ~book with
         | Ok st -> st
         | Error msg -> failwith ("relay audio join failed: " ^ msg)
       in
       let s1 = join "Alice" in
       let s2 = join "Bob" in
       check "relay audio students connected"
         (wait_until (fun () ->
            let a = S.snapshot s1 in
            let b = S.snapshot s2 in
            a.S.snap_status = S.Connected && a.S.snap_audio_available
            && b.S.snap_status = S.Connected && b.S.snap_audio_available)
            8.0);
       check "relay audio voice enable" (S.set_audio_enabled teacher true);
       check "relay audio state delivered"
         (wait_until (fun () ->
            (S.snapshot s1).S.snap_audio.P.ause_enabled
            && (S.snapshot s2).S.snap_audio.P.ause_enabled) 5.0);
       check "relay audio encrypted key ready"
         (wait_until (fun () ->
            (S.snapshot teacher).S.snap_audio.P.ause_encrypted
            && (S.snapshot teacher).S.snap_audio_key_ready
            && (S.snapshot s1).S.snap_audio_key_ready
            && (S.snapshot s2).S.snap_audio_key_ready) 5.0);
       check "relay audio udp transport confirmed"
         (wait_until (fun () ->
            (S.snapshot teacher).S.snap_audio_transport = "udp"
            && (S.snapshot s1).S.snap_audio_transport = "udp"
            && (S.snapshot s2).S.snap_audio_transport = "udp") 5.0);
       (* 等待客户端 UDP hello 在中继登记地址 *)
       Unix.sleepf 0.5;
       (* 伪造 token 的音频包应被中继丢弃 *)
       let raw_sock = Unix.socket Unix.PF_INET Unix.SOCK_DGRAM 0 in
       let forged : A.frame = {
         af_codec = A.codec_pcmu;
         af_flags = 0;
         af_seq = 1;
         af_ts_ms = 1000;
         af_token = "ffffffffffffffff";
         af_speaker = "teacher";
         af_payload = payload_a;
       } in
       (match A.encode_frame forged with
        | Some raw ->
            (try
               ignore
                 (Unix.sendto_substring raw_sock raw 0 (String.length raw) []
                    (Unix.ADDR_INET (Unix.inet_addr_loopback, udp_port)))
             with _ -> ())
        | None -> check "relay audio forged encode" false);
       Unix.sleepf 0.25;
       check "relay audio forged token rejected"
         (S.poll_audio_frames teacher = []
          && S.poll_audio_frames s1 = []
          && S.poll_audio_frames s2 = []);
       Unix.close raw_sock;
       check "relay audio teacher unmute"
         (S.set_teacher_muted teacher false);
       let s1_frames = ref [] in
       let s2_frames = ref [] in
       let deadline = Unix.gettimeofday () +. 3.0 in
       let last_send = ref 0.0 in
       while Unix.gettimeofday () < deadline
             && not (!s1_frames <> [] && !s2_frames <> []) do
         let now = Unix.gettimeofday () in
         if now -. !last_send > 0.15 then begin
           last_send := now;
           ignore (S.send_audio_frame teacher payload_a)
         end;
         s1_frames := !s1_frames @ S.poll_audio_frames s1;
         s2_frames := !s2_frames @ S.poll_audio_frames s2;
         ignore (S.poll_audio_frames teacher);
         Unix.sleepf 0.03
       done;
       check "relay audio teacher frame delivered to s1"
         (List.exists (fun (fr : A.frame) ->
            fr.A.af_speaker = "teacher" && fr.A.af_payload = payload_a)
            !s1_frames);
       check "relay audio teacher frame delivered to s2"
         (List.exists (fun (fr : A.frame) ->
            fr.A.af_speaker = "teacher" && fr.A.af_payload = payload_a)
            !s2_frames);
       let s1_id = (S.snapshot s1).S.snap_id in
       check "relay audio request floor" (S.request_audio_floor s1);
       check "relay audio request visible"
         (wait_until (fun () ->
            List.exists (fun (h : P.hand) -> h.P.hand_student_id = s1_id)
              (S.snapshot teacher).S.snap_hands) 5.0);
       check "relay audio grant floor"
         (S.grant_audio_floor teacher s1_id true);
       check "relay audio floor delivered"
         (wait_until (fun () ->
            (S.snapshot s1).S.snap_audio.P.ause_allowed_student_id = s1_id
            && (S.snapshot s2).S.snap_audio.P.ause_allowed_student_id = s1_id)
            5.0);
       check "relay audio non-allowed student blocked"
         (not (S.send_audio_frame s2 payload_b));
       let t_frames = ref [] in
       let s2_peer = ref [] in
       let deadline2 = Unix.gettimeofday () +. 3.0 in
       let last_send2 = ref 0.0 in
       while Unix.gettimeofday () < deadline2
             && not (!t_frames <> [] && !s2_peer <> []) do
         let now = Unix.gettimeofday () in
         if now -. !last_send2 > 0.15 then begin
           last_send2 := now;
           ignore (S.send_audio_frame s1 payload_b)
         end;
         t_frames := !t_frames @ S.poll_audio_frames teacher;
         s2_peer := !s2_peer @ S.poll_audio_frames s2;
         ignore (S.poll_audio_frames s1);
         Unix.sleepf 0.03
       done;
       check "relay audio student frame delivered to teacher"
         (List.exists (fun (fr : A.frame) ->
            fr.A.af_speaker = s1_id && fr.A.af_payload = payload_b)
            !t_frames);
       check "relay audio student frame delivered to peer"
         (List.exists (fun (fr : A.frame) ->
            fr.A.af_speaker = s1_id && fr.A.af_payload = payload_b)
            !s2_peer);
       (* 另一个教室不应收到本教室的音频帧 *)
       (match S.create_teacher_relay ~name:"TeacherB" ~relay_url:url ~book with
        | Error msg -> check ("relay audio room B create: " ^ msg) false
        | Ok tb ->
            check "relay audio room B connected"
              (wait_until (fun () ->
                 let ts = S.snapshot tb in
                 ts.S.snap_status = S.Connected && ts.S.snap_audio_available)
                 5.0);
            let room_b = (S.snapshot tb).S.snap_room in
            let sb =
              match S.join_student_relay ~name:"Carol" ~url ~room:room_b ~book with
              | Ok st -> st
              | Error msg -> failwith ("relay audio B join: " ^ msg)
            in
            check "relay audio room B student connected"
              (wait_until (fun () ->
                 let sn = S.snapshot sb in
                 sn.S.snap_status = S.Connected && sn.S.snap_audio_available)
                 5.0);
            ignore (S.set_audio_enabled tb true);
            ignore (wait_until (fun () ->
              (S.snapshot sb).S.snap_audio.P.ause_enabled) 5.0);
            Unix.sleepf 0.5;
            let leaked = ref false in
            for _ = 0 to 4 do
              ignore (S.send_audio_frame s1 payload_b);
              Unix.sleepf 0.05;
              if S.poll_audio_frames tb <> []
                 || S.poll_audio_frames sb <> []
              then leaked := true
            done;
            check "relay audio cross-room isolated" (not !leaked);
            S.leave_session sb;
            S.leave_session tb);
       S.leave_session s1;
       check "relay audio allowed cleared on leave"
         (wait_until (fun () ->
            (S.snapshot teacher).S.snap_audio.P.ause_allowed_student_id = "")
            5.0);
       (* 成员离开触发房间密钥轮换，剩余学生收到新密钥后仍可收听教师 *)
       ignore (S.poll_audio_frames s2);
       let s2_after = ref [] in
       let deadline3 = Unix.gettimeofday () +. 3.0 in
       let last_send3 = ref 0.0 in
       let got_rotated () =
         List.exists (fun (fr : Classroom_audio.frame) ->
           fr.Classroom_audio.af_speaker = "teacher"
           && fr.Classroom_audio.af_payload = payload_a) !s2_after
       in
       while Unix.gettimeofday () < deadline3 && not (got_rotated ()) do
         let now = Unix.gettimeofday () in
         if now -. !last_send3 > 0.15 then begin
           last_send3 := now;
           ignore (S.send_audio_frame teacher payload_a)
         end;
         s2_after := !s2_after @ S.poll_audio_frames s2;
         Unix.sleepf 0.03
       done;
       check "relay audio key rotation keeps audio working" (got_rotated ());
       S.leave_session s2;
       S.leave_session teacher;
       Unix.sleepf 0.3);
  (match relay_pid with
   | Some rpid when Sys.os_type = "Win32" ->
       ignore (Sys.command
         (Printf.sprintf "taskkill /F /PID %d >nul 2>nul" rpid))
   | Some rpid -> (try Unix.kill rpid Sys.sigterm with _ -> ())
   | None -> (try Unix.kill pid Sys.sigterm with _ -> ()));
  let wait_deadline = Unix.gettimeofday () +. 3.0 in
  let rec wait_child () =
    try
      match Unix.waitpid [Unix.WNOHANG] pid with
      | (0, _) ->
          if Unix.gettimeofday () < wait_deadline then begin
            Unix.sleepf 0.05;
            wait_child ()
          end
      | _ -> ()
    with _ -> ()
  in
  wait_child ();
  rm_rf base

let test_classroom_audio () =
  let module A = Classroom_audio in
  let samples =
    [0; 1; -1; 100; -100; 1000; -1000; 8000; -8000; 30000; -30000]
  in
  let sign_ok = ref true and err_ok = ref true in
  List.iter (fun s ->
    let d = A.decode_ulaw_sample (A.encode_ulaw_sample s) in
    if s >= 8 && d <= 0 then sign_ok := false;
    if s <= -8 && d >= 0 then sign_ok := false;
    if abs (d - s) > max 8 (abs s / 16) then err_ok := false) samples;
  check "audio ulaw sign" !sign_ok;
  check "audio ulaw roundtrip error" !err_ok;
  eq_int "audio ulaw zero" (A.decode_ulaw_sample (A.encode_ulaw_sample 0)) 0;
  let p1 =
    String.make A.frame_samples (Char.chr (A.encode_ulaw_sample 1000))
  in
  let p2 =
    String.make A.frame_samples (Char.chr (A.encode_ulaw_sample (-500)))
  in
  let mixed = A.mix_ulaw_payloads [p1; p2] in
  check "audio mix length" (Array.length mixed = A.frame_samples);
  check "audio mix sum" (abs (mixed.(0) - 500) <= 120);
  let out =
    A.pcm8k_to_output ~out_freq:16000 ~out_channels:2 ~big_endian:false
      (Array.make A.frame_samples 1000)
  in
  check "audio resample output length"
    (String.length out = (16000 / 50) * 2 * 2);
  let out_be =
    A.pcm8k_to_output ~out_freq:8000 ~out_channels:1 ~big_endian:true
      (Array.make A.frame_samples 1000)
  in
  check "audio resample big endian"
    (String.length out_be = 320
     && Char.code out_be.[0] = 0x03 && Char.code out_be.[1] = 0xE8);
  let frame : A.frame = {
    af_codec = A.codec_pcmu;
    af_flags = A.flag_vad;
    af_seq = 42;
    af_ts_ms = 123456;
    af_token = "0123456789abcdef";
    af_speaker = "stu-abc";
    af_payload = p1;
  } in
  (match A.encode_frame frame with
   | Some raw ->
       (match A.decode_frame raw with
        | Some f2 -> check "audio frame roundtrip" (f2 = frame)
        | None -> check "audio frame roundtrip" false);
       let corrupt i c =
         let b = Bytes.of_string raw in
         Bytes.set b i c;
         Bytes.unsafe_to_string b
       in
       check "audio frame rejects bad magic"
         (A.decode_frame (corrupt 0 'X') = None);
       check "audio frame rejects bad version"
         (A.decode_frame (corrupt 4 '\002') = None);
       let stripped = A.strip_token raw in
       (match A.decode_frame stripped with
        | Some f3 ->
            check "audio strip token decode"
              (f3.A.af_token = "" && f3.A.af_payload = p1
               && f3.A.af_seq = 42)
        | None -> check "audio strip token decode" false)
   | None -> check "audio frame encode" false);
  (match A.encode_frame { frame with A.af_codec = A.codec_opus } with
   | Some raw ->
       (match A.decode_frame raw with
        | Some f2 ->
            check "audio opus frame roundtrip" (f2.A.af_codec = A.codec_opus)
        | None -> check "audio opus frame roundtrip" false)
   | None -> check "audio opus frame encode" false);
  check "audio frame rejects empty token"
    (A.encode_frame { frame with A.af_token = "" } = None);
  check "audio frame rejects long speaker"
    (A.encode_frame { frame with A.af_speaker = String.make 33 'a' } = None);
  let pkt payload = { A.ap_codec = A.codec_pcmu; ap_payload = payload } in
  let jb = A.create_jitter_buffer ~jitter_ms:40 ~stale_ms:400 () in
  A.jitter_push jb ~speaker:"teacher" ~seq:0 ~packet:(pkt p1) ~now_ms:0;
  A.jitter_push jb ~speaker:"teacher" ~seq:2 ~packet:(pkt p2) ~now_ms:0;
  let pull now = A.jitter_pull jb ~speaker:"teacher" ~now_ms:now in
  check "audio jitter initial delay" (pull 10 = `Silence);
  check "audio jitter ordered frame" (pull 40 = `Audio (pkt p1));
  check "audio jitter missing frame lost" (pull 60 = `Lost);
  check "audio jitter buffered frame" (pull 80 = `Audio (pkt p2));
  (match A.jitter_stats jb ~speaker:"teacher" with
   | Some (r, l, d) ->
       check "audio jitter stats" (r = 2 && l = 1 && d = 0)
   | None -> check "audio jitter stats" false);
  A.jitter_push jb ~speaker:"teacher" ~seq:0 ~packet:(pkt p1) ~now_ms:80;
  (match A.jitter_stats jb ~speaker:"teacher" with
   | Some (_, _, d) -> check "audio jitter duplicate" (d = 1)
   | None -> check "audio jitter duplicate" false);
  check "audio jitter stale inactive" (pull 1000 = `Inactive);
  check "audio jitter stream removed" (A.jitter_speakers jb = []);
  A.jitter_push jb ~speaker:"teacher" ~seq:10 ~packet:(pkt p1) ~now_ms:2000;
  check "audio jitter stream reset"
    (A.jitter_pull jb ~speaker:"teacher" ~now_ms:2039 = `Silence
     && A.jitter_pull jb ~speaker:"teacher" ~now_ms:2040 = `Audio (pkt p1))

let test_classroom_crypto () =
  let module C = Classroom_crypto in
  let rt s =
    match C.b64_decode (C.b64_encode s) with Some d -> d = s | None -> false
  in
  check "crypto base64 roundtrip"
    (rt "" && rt "f" && rt "fo" && rt "foo"
     && rt (String.init 32 (fun i -> Char.chr ((i * 7 + 3) land 255)))
     && rt (String.init 12 (fun i -> Char.chr ((i * 11 + 1) land 255))));
  check "crypto base64 rejects invalid"
    (C.b64_decode "!!!!" = None && C.b64_decode "AAA" = None
     && C.b64_decode "A===" = None);
  let key = C.generate_key () and nonce = C.generate_nonce () in
  check "crypto key lengths"
    (String.length key = 32 && String.length nonce = 12);
  let msg = "hello audio frame payload" in
  let adata = "LABA1:1:0:7:123:teacher" in
  let ct =
    match C.aead_encrypt ~key ~nonce ~adata msg with
    | Some s -> s
    | None -> ""
  in
  check "crypto aead roundtrip"
    (String.length ct > String.length msg
     && C.aead_decrypt ~key ~nonce ~adata ct = Some msg);
  let tampered =
    if String.length ct = 0 then ""
    else
      let b = Bytes.of_string ct in
      let i = String.length ct - 1 in
      Bytes.set b i (Char.chr (Char.code (Bytes.get b i) lxor 0x01));
      Bytes.unsafe_to_string b
  in
  check "crypto aead tamper rejected"
    (C.aead_decrypt ~key ~nonce ~adata tampered = None);
  check "crypto aead wrong adata rejected"
    (C.aead_decrypt ~key ~nonce ~adata:(adata ^ "x") ct = None);
  check "crypto aead wrong nonce rejected"
    (C.aead_decrypt ~key ~nonce:(C.generate_nonce ()) ~adata ct = None);
  (match C.x25519_gen_key (), C.x25519_gen_key () with
   | Some (tpriv, tpub), Some (spriv, spub) ->
       let room_key = C.generate_key () in
       let spub_b64 = C.b64_encode spub in
       let tpub_b64 = C.b64_encode tpub in
       (match
          C.wrap_room_key ~teacher_priv:tpriv ~student_pub_b64:spub_b64
            ~student_id:"s1" ~room:"ABCDEF" ~key:room_key
        with
        | Ok (nb, wb) ->
            check "crypto wrap unwrap room key"
              (match
                 C.unwrap_room_key ~student_priv:spriv
                   ~teacher_pub_b64:tpub_b64 ~student_id:"s1"
                   ~room:"ABCDEF" ~nonce_b64:nb ~wrapped_b64:wb
               with
               | Ok k -> k = room_key
               | Error _ -> false);
            check "crypto unwrap wrong student rejected"
              (match
                 C.unwrap_room_key ~student_priv:spriv
                   ~teacher_pub_b64:tpub_b64 ~student_id:"s2"
                   ~room:"ABCDEF" ~nonce_b64:nb ~wrapped_b64:wb
               with
               | Error _ -> true
               | Ok _ -> false);
            let wb_bad =
              match C.b64_decode wb with
              | Some raw ->
                  let b = Bytes.of_string raw in
                  if Bytes.length b > 0 then
                    Bytes.set b 0
                      (Char.chr (Char.code (Bytes.get b 0) lxor 0x01));
                  C.b64_encode (Bytes.unsafe_to_string b)
              | None -> wb
            in
            check "crypto unwrap tampered rejected"
              (match
                 C.unwrap_room_key ~student_priv:spriv
                   ~teacher_pub_b64:tpub_b64 ~student_id:"s1"
                   ~room:"ABCDEF" ~nonce_b64:nb ~wrapped_b64:wb_bad
               with
               | Error _ -> true
               | Ok _ -> false)
        | Error _ -> check "crypto wrap room key" false)
   | _ -> check "crypto x25519 keygen" false);
  let n1 = C.audio_nonce ~speaker:"teacher" ~seq:1 in
  let n2 = C.audio_nonce ~speaker:"teacher" ~seq:2 in
  let n3 = C.audio_nonce ~speaker:"s1" ~seq:1 in
  check "crypto audio nonce unique"
    (String.length n1 = 12 && n1 <> n2 && n1 <> n3)

let test_opus_codec () =
  if Sys.win32 then
    check "opus library available on windows" (Opus_codec.available ());
  if not (Opus_codec.available ()) then
    check "opus fallback to pcmu available" true
  else
    match Opus_codec.encoder_create (), Opus_codec.decoder_create () with
    | Some enc, Some dec ->
        let frame =
          Array.init 160 (fun i ->
            int_of_float
              (8000.0 *. sin (2.0 *. Float.pi *. 440.0 *. float i /. 8000.0)))
        in
        let pkts = ref [] in
        for _ = 1 to 8 do
          (match Opus_codec.encoder_encode enc frame with
           | Some p -> pkts := p :: !pkts
           | None -> check "opus encode frame" false)
        done;
        check "opus encode packets"
          (List.length !pkts >= 1
           && List.for_all (fun p ->
                String.length p > 0 && String.length p < 300) !pkts);
        (match !pkts with
         | p :: _ ->
             (match Opus_codec.decoder_decode dec p with
              | Some a ->
                  check "opus decode audio"
                    (Array.length a = 160
                     && Classroom_dsp.frame_rms a > 100.0)
              | None -> check "opus decode audio" false)
         | [] -> check "opus decode audio" false);
        (match Opus_codec.decoder_plc dec with
         | Some a -> check "opus plc frame" (Array.length a = 160)
         | None -> check "opus plc frame" false)
    | _ -> check "opus create encoder/decoder" false

let test_classroom_dsp () =
  let module D = Classroom_dsp in
  let sine amp freq =
    Array.init 160 (fun i ->
      int_of_float
        (amp *. sin (2.0 *. Float.pi *. freq *. float i /. 8000.0)))
  in
  let agc = D.create_agc () in
  let quiet = sine 500.0 440.0 in
  let out_rms = ref 0.0 in
  for _ = 1 to 30 do
    out_rms := D.frame_rms (D.process_agc agc quiet)
  done;
  check "dsp agc boosts quiet" (!out_rms > 1200.0);
  let agc2 = D.create_agc () in
  let loud = sine 15000.0 440.0 in
  let out_loud = ref 0.0 in
  for _ = 1 to 30 do
    out_loud := D.frame_rms (D.process_agc agc2 loud)
  done;
  check "dsp agc limits loud" (!out_loud < 10000.0);
  let agc3 = D.create_agc () in
  let silence = Array.make 160 0 in
  check "dsp agc silence zeros" (D.process_agc agc3 silence = silence);
  let ns = D.create_ns () in
  let noise = sine 60.0 440.0 in
  let ns_out = ref noise in
  for _ = 1 to 60 do ns_out := D.process_ns ns noise done;
  check "dsp ns gate attenuates noise"
    (D.ns_current_gain ns < 0.35 && D.frame_rms !ns_out < 40.0);
  let speech = sine 3000.0 440.0 in
  let speech_out = ref speech in
  for _ = 1 to 10 do speech_out := D.process_ns ns speech done;
  check "dsp ns keeps speech"
    (D.ns_current_gain ns > 0.8 && D.frame_rms !speech_out > 1500.0);
  let l = 128 in
  let aec = D.create_aec ~filter_len:l () in
  let far_hist = Array.make (l + 160) 0.0 in
  let out_last = ref (Array.make 160 0) in
  let near_last = ref (Array.make 160 0) in
  let state = ref 123456789 in
  let next_rand () =
    state := (!state * 1103515245 + 12345) land 0x7fffffff;
    (!state mod 16001) - 8000
  in
  for _ = 1 to 80 do
    let f = Array.init 160 (fun _ -> float_of_int (next_rand ())) in
    let tail = Array.sub far_hist 160 l in
    Array.blit tail 0 far_hist 0 l;
    Array.blit f 0 far_hist l 160;
    let near = Array.map (fun x -> int_of_float (x *. 0.6)) f in
    near_last := near;
    out_last := D.process_aec aec ~near ~far:far_hist
  done;
  let near_e = D.frame_energy !near_last in
  let res_e = D.frame_energy !out_last in
  check "dsp aec reduces echo" (near_e > 0.0 && res_e < near_e *. 0.35);
  let near_small = sine 500.0 440.0 in
  let out_zero =
    D.process_aec aec ~near:near_small ~far:(Array.make (l + 160) 0.0)
  in
  check "dsp aec idle passthrough" (out_zero = near_small)

let test_relay_presets () =
  let module R = Relay_presets in
  check "relay preset valid url"
    (R.valid_relay_url "wss://relay.example.com/ws"
     && R.valid_relay_url "ws://127.0.0.1:8766/ws"
     && not (R.valid_relay_url "http://relay.example.com/ws")
     && not (R.valid_relay_url "wss://")
     && not (R.valid_relay_url "wss://relay example.com/ws"));
  let json =
    {|{"presets":[
       {"label_key":"classroom.relay_region_hk","url":"wss://relay-hk.example.com/ws"},
       {"label":"My Node","url":" ws://127.0.0.1:8766/ws "},
       "wss://relay-string.example.com/ws",
       {"label":"bad","url":"https://bad.example.com/ws"},
       {"label":"dup","url":"wss://relay-hk.example.com/ws"}
    ]}|}
  in
  let ps = R.parse_string json in
  eq_int "relay preset parse count" (List.length ps) 4;
  (match ps with
   | a :: b :: c :: _ ->
       eq_str "relay preset label key" a.R.rp_label
         (Locale.tr "classroom.relay_region_hk");
       eq_str "relay preset label explicit" b.R.rp_label "My Node";
       eq_str "relay preset url trimmed" b.R.rp_url "ws://127.0.0.1:8766/ws";
       eq_str "relay preset string entry" c.R.rp_url
         "wss://relay-string.example.com/ws"
   | _ -> check "relay preset parse shape" false);
  eq_int "relay preset load dedup" (List.length (R.load ~override:(Some json) ())) 3;
  check "relay preset invalid json empty" (R.parse_string "{bad" = []);
  let bundled = R.read_file "assets/relay_presets.json" in
  eq_int "relay bundled preset count" (List.length bundled) 4;
  check "relay bundled preset urls"
    (List.for_all (fun (p : R.preset) -> R.valid_relay_url p.R.rp_url) bundled);
  let many =
    String.concat ","
      (List.init 15 (fun i -> Printf.sprintf {|"wss://r%d.example.com/ws"|} i))
    ^ {|,"wss://r0.example.com/ws"|}
  in
  let loaded = R.load ~override:(Some ("[" ^ many ^ "]")) () in
  check "relay presets dedup and limit" (List.length loaded = 12);
  let tmp =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "lab_relay_presets_%d.json" (Unix.getpid ()))
  in
  let oc = open_out_bin tmp in
  output_string oc json;
  close_out oc;
  let loaded_file = R.load ~override:(Some tmp) () in
  eq_int "relay presets file override" (List.length loaded_file) 3;
  (try Sys.remove tmp with _ -> ())

let () =
  test_db ();
  test_translate ();
  test_notes_import ();
  test_pdf_lazy_text ();
  test_pdf_export ();
  test_gui_plugin_registry ();
  test_locale_languages ();
  test_kernel_plugin_ui_contributions ();
  test_format_plugin_framework ();
  test_builtin_gui_plugin ();
  test_external_plugins ();
  test_native_plugins ();
  test_tls_deps ();
  test_http_client ();
  test_proxy ();
  test_classroom ();
  test_classroom_relay ();
  test_classroom_relay_tls ();
  test_classroom_relay_audio ();
  test_classroom_audio ();
  test_classroom_crypto ();
  test_opus_codec ();
  test_classroom_dsp ();
  test_relay_presets ();
  test_plugin_market ();
  Printf.printf "core tests: %d checks, %d failures\n%!" !checks !failures;
  if !failures > 0 then exit 1
