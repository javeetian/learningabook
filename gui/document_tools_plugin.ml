(** 内置 GUI 插件：文档工具（导入笔记、导出笔记/当前页、打印页面/笔记、文档属性）。
    从「文件」菜单迁移到「插件」菜单，作为插件贡献入口，避免菜单重复。 *)

open Gui_plugin_intf

let name = "DocumentTools"
let version = "1.0.0"
let description = "Import, export, print and document properties tools"

include Defaults

let description_key = Some "plugin.document_tools.desc"

let get_last_dir () =
  match !Runtime_state.db_ref with
  | Some db ->
      (match Db.load_setting db "last_dir" with
       | Some d ->
           let d = Path_utils.normalize_path d in
           if Sys.file_exists d && Sys.is_directory d then d
           else (try Sys.getenv "HOME" with Not_found -> "/")
       | None -> (try Sys.getenv "HOME" with Not_found -> "/"))
  | None -> (try Sys.getenv "HOME" with Not_found -> "/")

let import_notes () =
  match !Runtime_state.kernel_ref with
  | Some k ->
      (match (Kernel.get_ctx k).Plugin_intf.current_book with
       | Some book ->
           let dir = Filename.dirname book.Plugin_intf.file_path in
           let initial_dir =
             if dir <> "" && Sys.file_exists dir && Sys.is_directory dir
             then dir
             else get_last_dir ()
           in
           File_dialog.open_notes_dialog
             ~theme:(Ui_theme.current_theme_mode ())
             ~initial_dir
             ~on_open:(Export_ui.import_notes_markdown) ()
       | None ->
           Ui_dialogs.show_info_dialog (Locale.tr "export.no_book"))
  | None -> Ui_dialogs.show_info_dialog (Locale.tr "export.no_book")

let menu_item id label order action : menu_item =
  { mi_id = id;
    mi_label = label;
    mi_section = Menu_tools;
    mi_order = order;
    mi_enabled = None;
    mi_action = (fun _ctx -> action ()) }

let menu_items (_ctx : gui_context) : menu_item list =
  [ menu_item "document-import-notes" (Locale.tr "menu.import_notes") 20
      import_notes;
    menu_item "document-export-notes-md" (Locale.tr "menu.export_notes") 30
      Export_ui.export_notes_markdown;
    menu_item "document-export-notes-pdf"
      (Locale.tr "menu.export_notes_pdf") 40 Export_ui.export_notes_pdf;
    menu_item "document-export-page-image"
      (Locale.tr "menu.export_page_image") 50
      Export_ui.export_current_page_image;
    menu_item "document-export-page-text"
      (Locale.tr "menu.export_page_text") 60
      Export_ui.export_current_page_text;
    menu_item "document-print-pages" (Locale.tr "menu.print_pages") 70
      (fun () -> !Runtime_state.print_pages_ref ());
    menu_item "document-print-notes" (Locale.tr "menu.print_notes") 80
      Export_ui.print_notes_highlights;
    menu_item "document-properties" (Locale.tr "menu.doc_properties") 90
      Export_ui.show_document_properties;
  ]

let toolbar_items (_ctx : gui_context) : toolbar_item list = []
let handle_request (_ctx : gui_context) (_req : string) : string option = None
