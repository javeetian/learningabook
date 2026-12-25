(** 界面语言选择弹窗：列出翻译功能支持的全部语言，显示本族语名称，点击即切换。 *)

open Ui_dialogs
open Ui_fallback_text

let show_language_chooser ~(current : string) ~(on_select : Locale.lang -> unit)
    () : unit =
  let open Bogue in
  let c = dialog_colors () in
  let w = 540 in
  let content_w = w - 40 in
  let codes =
    List.map (fun (l : Translate.language_option) -> l.Translate.lo_code)
      Translate.language_registry
  in
  let cols = 4 in
  let gap = 3 in
  let cell_h = 26 in
  let cell_w = (content_w - (cols - 1) * gap) / cols in
  let arr = Array.of_list codes in
  let total = Array.length arr in
  let rows = (total + cols - 1) / cols in
  let grid_h = rows * cell_h + max 0 (rows - 1) * gap in
  let current = Locale.lang_from_string current in
  let finish code =
    close_modal ();
    let code = Locale.lang_from_string code in
    if code <> current then on_select code
  in
  let grid_widget =
    Widget.sdl_area ~w:content_w ~h:grid_h
      ~style:(Style.of_bg (Style.opaque_bg c.dc_card)) ()
  in
  let grid_area = Widget.get_sdl_area grid_widget in
  let grid_room = Layout.resident ~w:content_w ~h:grid_h grid_widget in
  Sdl_area.clear grid_area;
  Sdl_area.add grid_area ~name:"ui_language_grid" (fun renderer ->
      Array.iteri (fun i code ->
          let col = i mod cols and row = i / cols in
          let x = col * (cell_w + gap) and y = row * (cell_h + gap) in
          let selected = Locale.lang_from_string code = current in
          let (fr, fg, fb) = if selected then c.dc_selected else c.dc_card in
          let rect = Tsdl.Sdl.Rect.create ~x ~y ~w:cell_w ~h:cell_h in
          ignore (Tsdl.Sdl.set_render_draw_color renderer fr fg fb 255);
          ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect));
          let (br, bg, bb) = if selected then c.dc_accent else c.dc_line in
          ignore (Tsdl.Sdl.set_render_draw_color renderer br bg bb 255);
          ignore (Tsdl.Sdl.render_draw_rect renderer (Some rect));
          let (tr, tg, tb) = if selected then c.dc_accent else c.dc_text in
          let label = Locale.display_text (Locale.native_language_name code) in
          let max_chars = 18 in
          let n = String.length label in
          let pos = ref 0 and count = ref 0 in
          while !pos < n && !count < max_chars do
            pos := Engine.utf8_next_pos label !pos;
            incr count
          done;
          let label = if !pos >= n then label else String.sub label 0 !pos ^ "..." in
          draw_fallback_text_line ~x_off:(x + 8) ~y_off:y renderer
            ~size:12 ~line_h:cell_h ~fg:(tr, tg, tb) label
        ) arr);
  Sdl_area.update grid_area;
  Widget.add_connection grid_widget
    (Widget.connect_main grid_widget grid_widget
       (fun _ _ ev ->
         let kind = Trigger.event_kind ev in
         let button =
           if kind = `Mouse_button_down
           then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
           else 0
         in
         if kind = `Finger_down || button = 1 then begin
           let mx, my = Mouse.pointer_pos ev in
           let x = mx - Layout.xpos grid_room in
           let y = my - Layout.ypos grid_room in
           let col = x / (cell_w + gap) in
           let row = y / (cell_h + gap) in
           let rx = x - col * (cell_w + gap) in
           let ry = y - row * (cell_h + gap) in
           if col >= 0 && col < cols && row >= 0 && row < rows
              && rx >= 0 && rx < cell_w && ry >= 0 && ry < cell_h
           then begin
             let idx = row * cols + col in
             if idx < total then finish arr.(idx)
           end
         end)
       Trigger.buttons_down);
  let title_room =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "menu.language"))
  in
  let close_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "font.close")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"language_chooser_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(content_w - 96) ~h:30 ();
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"language_chooser_popup" ~sep:8 ~hmargin:20 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c)
      [ title_room;
        dialog_separator ~w:content_w ~color:c.dc_line;
        grid_room;
        footer ]
  in
  show_modal popup
