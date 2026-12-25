(** 应用快捷键绑定：翻页/章节、PDF 工具与缩放、视图开关、搜索、打印、书签、快照与弹窗关闭。 *)

open Runtime_state
open Fixed_layout
open Drawing_annotations
open Status_navigation
open Pdf_view_ops
open Left_panel
open Selection_menu
open Ui_dialogs
open App_layout_runtime
open Tabs_model
open Bogue

let build ~(layout : Layout.t) =
  let text_editing_active () =
    !editing_note_id <> None || !new_note_editing_id <> None
    || Input_field.any_active () || Note_editor.any_active ()
  in
  let shortcuts = Main.shortcuts_empty () in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.left (fun _ ->
      if not (text_editing_active ()) then go_page (-1)) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.right (fun _ ->
      if not (text_editing_active ()) then go_page 1) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.pageup (fun _ ->
      if not (text_editing_active ()) then go_chapter (-1)) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.pagedown (fun _ ->
      if not (text_editing_active ()) then go_chapter 1) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.h (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "hand") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.v (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "select") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.b (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "toggle_region") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.p (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "toggle_ink") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.a (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "toggle_arrow") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.u (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "toggle_rect") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.s (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "toggle_stamp") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.delete (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        match !selected_drawing_id_ref with
        | Some id -> Region_drawing_ui.delete_drawing_annotation id
        | None -> ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.r (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "rotate") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.c (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref && !pdf_mode_ref then
        pdf_view_action "toggle_continuous") in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.f (fun _ ->
      if not (text_editing_active ()) then open_search ()) in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.p (fun _ ->
      if not (text_editing_active ()) then !print_pages_ref ()) in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.t (fun _ ->
      if not (text_editing_active ()) then !new_tab_dialog_ref ()) in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.d (fun _ ->
      if not (text_editing_active ()) then toggle_bookmark_current_page ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f3 (fun _ ->
      if not (Note_editor.any_active ()) then search_next ()) in
  let shortcuts = Main.shortcuts_add shortcuts ~keymod:Tsdl.Sdl.Kmod.shift
      Tsdl.Sdl.K.f3 (fun _ ->
      if not (Note_editor.any_active ()) then search_prev ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.home (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then go_page_abs 1) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.kend (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        go_page_abs (List.length !engine_pages)) in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.equals (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "zoom_in") in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.plus (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "zoom_in") in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.kp_plus (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "zoom_in") in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.minus (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "zoom_out") in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.kp_minus (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "zoom_out") in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.k0 (fun _ ->
      if not (text_editing_active ()) && !fixed_mode_ref then
        pdf_view_action "fit_page") in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f5 (fun _ ->
      !toggle_tabs_ref ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f6 (fun _ ->
      !toggle_toolbar_ref ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f7 (fun _ ->
      !toggle_statusbar_ref ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f8 (fun _ ->
      !toggle_sidebar_ref `Left) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f9 (fun _ ->
      if notes_ui_enabled () then !toggle_sidebar_ref `Right) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f10 (fun _ ->
      !toggle_menubar_ref ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f11 (fun _ ->
      !toggle_fullscreen_ref ()) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.f12 (fun _ ->
      !toggle_zen_ref ()) in
  let snapshot_path () =
    match Sys.getenv_opt "EBOOK_SNAPSHOT_FILE" with
    | Some p -> p
    | None -> Filename.concat (Engine.get_data_dir ()) "snapshot.png" in
  let shortcuts = Main.shortcuts_add_ctrl shortcuts Tsdl.Sdl.K.f12 (fun _ ->
      save_window_snapshot layout (snapshot_path ())) in
  let shortcuts = Main.shortcuts_add shortcuts Tsdl.Sdl.K.escape (fun _ ->
      close_selection_menu ();
      close_modal ();
      if !search_active_ref && not (Note_editor.any_active ()) then
        close_search ()) in
  let shortcuts =
    List.fold_left (fun acc (r : Gui_plugin_registry.resolved_shortcut_item) ->
      let action _ = r.Gui_plugin_registry.rsi_action () in
      match r.Gui_plugin_registry.rsi_ctrl, r.Gui_plugin_registry.rsi_shift with
      | true, true -> Main.shortcuts_add_ctrl_shift acc r.rsi_key action
      | true, false -> Main.shortcuts_add_ctrl acc r.rsi_key action
      | false, true ->
          Main.shortcuts_add acc ~keymod:Tsdl.Sdl.Kmod.shift r.rsi_key action
      | false, false -> Main.shortcuts_add acc r.rsi_key action
    ) shortcuts
      (Gui_plugin_registry.resolved_shortcuts Gui_plugin_registry.default)
  in
  shortcuts
