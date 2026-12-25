(** 文档操作：高亮/笔记增删、主题切换、surface 保存 BMP。 *)

open Runtime_state
open Ui_colors
open Ui_theme
open Selection_model
open Selection_menu
open Document_session
open Fixed_page_render
open Left_panel
open Status_navigation
open Tabs_model
open App_chrome
open Bogue

let delete_highlight_by_id (highlight_id : int) =
  (match !db_ref with
   | Some db -> (try Db.remove_highlight db highlight_id with _ -> ())
   | None -> ());
  Hashtbl.remove collapsed_highlight_ids highlight_id;
  (match !focused_highlight_id with
   | Some id when id = highlight_id -> focused_highlight_id := None
   | _ -> ());
  !ensure_notes_visible_ref ();
  refresh_page_highlights ();
  render_underlines_only ();
  !refresh_notes_ref ()

(** 删除一条笔记并刷新笔记栏和阅读区下划线 *)
let delete_note_by_id (note_id : int) =
  (match !db_ref with
   | Some db -> (try Db.delete_note db note_id with _ -> ())
   | None -> ());
  Hashtbl.remove collapsed_note_ids note_id;
  if !editing_note_id = Some note_id then begin
    (try Tsdl.Sdl.stop_text_input () with _ -> ());
    editing_note_id := None;
    Note_editor.clear_active_editor ()
  end;
  if !new_note_editing_id = Some note_id then new_note_editing_id := None;
  (match !note_edit_draft with
   | Some (id, _, _, _) when id = note_id -> note_edit_draft := None
   | _ -> ());
  (match !focused_note_id with
   | Some id when id = note_id -> focused_note_id := None
   | _ -> ());
  !ensure_notes_visible_ref ();
  refresh_page_notes ();
  render_underlines_only ();
  !refresh_notes_ref ()

(** 把选中范围保存为高亮；保存后高亮仍留在页面上 *)
let add_highlight_range ?(color = default_highlight_color)
    ?(style = "highlight") (ch : int) (s : int) (e : int) =
  if not (plugin_enabled "Notes") then ()
  else
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      let text = selected_text ch s e in
      if text <> "" then begin
        (try
           ignore (Db.add_highlight ~chapter_index:ch ~style db
                     (current_book_id ()) (current_page_1 ())
                     s e text color)
         with exn ->
           Printf.eprintf "[Highlight] add failed: %s\n%!"
             (Printexc.to_string exn));
        !ensure_notes_visible_ref ();
        refresh_page_highlights ();
        render_underlines_only ();
        !refresh_notes_ref ()
      end
  | _ -> ()

(** 为选区新建空白笔记并立即进入编辑；已有高亮时关联到该高亮，
    未高亮时不自动创建高亮。 *)
let create_blank_note_for_range (ch : int) (s : int) (e : int)
    (highlight_opt : Db.highlight option) =
  if not (plugin_enabled "Notes") then ()
  else
  match !db_ref with
  | Some db when current_book_id () <> "" ->
      let book_id = current_book_id () in
      reset_selection ();
      let highlight_id =
        match highlight_opt with
        | Some h -> Some h.Db.h_id
        | None -> None
      in
      let nid =
        try
          Db.add_note ~chapter_index:ch ~char_offset:s ~char_end_offset:e
            db book_id (current_page_1 ()) highlight_id ""
        with exn ->
          Printf.eprintf "[Notes] add failed: %s\n%!"
            (Printexc.to_string exn);
          -1
      in
      if nid >= 0 then begin
        Hashtbl.remove collapsed_note_ids nid;
        refresh_page_notes ();
        render_underlines_only ();
        editing_note_id := Some nid;
        new_note_editing_id := Some nid;
        note_edit_draft := None;
        focused_note_id := Some nid;
        focused_highlight_id := None;
        scroll_to_focused_ref := true;
        !ensure_notes_visible_ref ();
        !refresh_notes_ref ()
      end
  | _ -> ()

let set_theme_now (theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ]) =
  match !kernel_ref with
  | None -> ()
  | Some kernel ->
      Kernel.set_theme kernel theme;
      let theme = current_theme_mode () in
      Palette.apply theme;
      reset_selection_menu ();
      (match !root_layout_ref with
       | Some root ->
           Layout.set_background root (Some (Layout.opaque_bg (chrome_bg_rgb ())));
           Palette.set_window_bg root ~theme
       | None -> ());
      (match !db_ref with
       | Some db ->
           Db.save_setting db "theme"
             (match theme with
              | `Light -> "light"
              | `Dark -> "dark"
              | `Paper -> "paper"
              | `Ocean -> "ocean"
              | `Forest -> "forest"
              | `Custom -> "custom");
           if theme = `Custom then
             Db.save_setting db "custom_selected"
               (match Styles.get_active_custom_id () with
                | Some id -> string_of_int id
                | None -> "")
       | None -> ());
      !do_refresh_menubar ();
      !do_refresh_toolbar ();
      (try !refresh_tabs_bar_ref () with _ -> ());
      !apply_chrome_theme_ref ();
      refresh_toc ();
      render_cur ();
      refresh_statusbar ();
      !refresh_notes_ref ();
      apply_titlebar_theme ();
      !relayout_ref ();
      Gui_plugin_registry.dispatch_theme_change Gui_plugin_registry.default theme

(** 把 SDL surface 转为 24 位 RGB 并保存为 BMP，供系统打印使用 *)
let save_surface_bmp (surface : Tsdl.Sdl.surface) (path : string) : bool =
  match Tsdl.Sdl.convert_surface_format surface Tsdl.Sdl.Pixel.format_rgb24 with
  | Ok conv ->
      let ok =
        match Tsdl.Sdl.save_bmp conv path with
        | Ok () -> true
        | Error _ -> false
      in
      Tsdl.Sdl.free_surface conv;
      ok
  | Error _ -> false
