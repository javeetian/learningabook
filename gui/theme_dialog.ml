(** 自定义主题编辑与管理弹窗。 *)

open Runtime_state
open Ui_dialogs
open Ui_theme
open Ui_theme_files
open Ui_colors

type host = {
  h_do_refresh_menubar : unit -> unit;
  h_set_theme_now : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ] -> unit;
}

let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () = match !host_ref with Some h -> h | None -> failwith "theme dialog host not initialized"
let h_do_refresh_menubar () = (get_host ()).h_do_refresh_menubar ()
let h_set_theme_now t = (get_host ()).h_set_theme_now t

let show_custom_theme_dialog () =
  let open Bogue in
  let c = dialog_colors () in
  let content_w = 460 in
  let label_w = 170 in
  let input_w = 180 in
  let swatch_w = 30 in
  let preview_h = 160 in
  let active_entry =
    match Styles.get_active_custom_id () with
    | Some id -> Styles.find_custom_theme id
    | None -> None
  in
  let (initial_name, custom) =
    match current_theme_mode (), active_entry with
    | `Custom, Some e -> (e.Styles.ct_name, e.Styles.ct_theme)
    | _ ->
        let base = Locale.tr "custom.default_name" in
        let names =
          List.map (fun (e : Styles.custom_theme_entry) ->
            String.lowercase_ascii (String.trim e.Styles.ct_name))
            (Styles.get_custom_themes ())
        in
        let rec pick n =
          let cand =
            if n <= 1 then base else base ^ " " ^ string_of_int n
          in
          if List.mem (String.lowercase_ascii cand) names then pick (n + 1)
          else cand
        in
        (pick 1, Styles.default_custom_theme)
  in
  let error_label =
    Widget.label ~size:12 ~align:Draw.Min
      ~fg:(Draw.opaque (if rgb_is_dark c.dc_card then (255, 140, 130)
                         else (190, 60, 50))) ""
  in
  let make_input ?(max_chars = 9) ?(width = input_w)
      ?(on_change = fun _ -> ()) initial =
    let inp =
      Input_field.create ~font_size:14 ~width ~height:30
        ~prompt:initial ~max_chars
        ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text ~prompt_rgb:c.dc_muted
        ~border_rgb:c.dc_input_border ~on_change initial
    in
    let room =
      match Input_field.layout inp with
      | Some r -> r
      | None -> Layout.empty ~w:width ~h:30 ()
    in
    (inp, room)
  in
  let make_swatch rgb =
    let w =
      Widget.box ~w:swatch_w ~h:24
        ~style:(Style.of_bg (Style.opaque_bg rgb)) ()
    in
    (w, Layout.resident ~w:swatch_w ~h:30 w)
  in
  let set_swatch w rgb =
    Box.set_style (Widget.get_box w) (Style.of_bg (Style.opaque_bg rgb));
    Widget.update w
  in
  let clear_error () =
    Widget.set_text error_label "";
    Widget.update error_label
  in
  let bg_rgb_ref = ref custom.Styles.bg_color in
  let text_rgb_ref = ref custom.Styles.text_color in
  let side_rgb_ref = ref custom.Styles.sidebar_bg in
  let accent_rgb_ref = ref custom.Styles.accent_color in
  (* ── 实时效果预览（样片） ── *)
  let preview_widget =
    Widget.sdl_area ~w:content_w ~h:preview_h
      ~style:(Style.of_bg (Style.opaque_bg custom.Styles.bg_color)) ()
  in
  let preview_area = Widget.get_sdl_area preview_widget in
  let preview_room = Layout.resident ~w:content_w ~h:preview_h preview_widget in
  let preview_title_font =
    try Engine.open_font ~size:17 (reader_font_path ())
    with _ -> Engine.open_font ~size:17 Engine.default_font_path
  in
  let preview_body_font =
    try Engine.open_font ~size:13 (reader_font_path ())
    with _ -> Engine.open_font ~size:13 Engine.default_font_path
  in
  let render_preview () =
    let (br, bg, bb) = !bg_rgb_ref in
    let (tr, tg, tb) = !text_rgb_ref in
    let (sr, sg, sb) = !side_rgb_ref in
    let (ar, ag, ab) = !accent_rgb_ref in
    let (or_, og, ob) = c.dc_line in
    let sidebar_w = 108 in
    Sdl_area.clear preview_area;
    Sdl_area.add preview_area ~name:"preview" (fun renderer ->
        let fill (r, g, b) x y w h =
          ignore (Tsdl.Sdl.set_render_draw_color renderer r g b 255);
          let rect = Tsdl.Sdl.Rect.create ~x ~y ~w ~h in
          ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect))
        in
        let draw_text (font : Engine.font) x y text (r, g, b) =
          let color = Tsdl.Sdl.Color.create ~r ~g ~b ~a:255 in
          match Tsdl_ttf.Ttf.render_utf8_blended font.Engine.ttf text color with
          | Ok surface ->
              (match Tsdl.Sdl.create_texture_from_surface renderer surface with
               | Ok tex ->
                   (match Tsdl.Sdl.query_texture tex with
                    | Ok (_, _, (tw, th)) ->
                        let dst = Tsdl.Sdl.Rect.create ~x ~y ~w:tw ~h:th in
                        ignore (Tsdl.Sdl.render_copy renderer tex ~dst)
                    | Error _ -> ());
                   Tsdl.Sdl.destroy_texture tex
               | Error _ -> ());
              Tsdl.Sdl.free_surface surface
          | Error _ -> ()
        in
        let line_color = rgb_mix (ar, ag, ab) (sr, sg, sb) 0.35 in
        let item_bg = rgb_mix (ar, ag, ab) (sr, sg, sb) 0.22 in
        (* 页面背景 + 侧栏/界面背景 *)
        fill (br, bg, bb) 0 0 content_w preview_h;
        fill (sr, sg, sb) 0 0 sidebar_w preview_h;
        fill line_color sidebar_w 0 1 preview_h;
        fill item_bg 4 38 (sidebar_w - 8) 24;
        draw_text preview_body_font 10 10
          (Locale.tr "custom.preview_sidebar") (ar, ag, ab);
        for i = 0 to 2 do
          let label = Locale.tr "custom.preview_item" ^ " " ^ string_of_int (i + 1) in
          draw_text preview_body_font 10 (40 + i * 26) label (ar, ag, ab)
        done;
        (* 正文文字 *)
        let px = sidebar_w + 16 in
        draw_text preview_title_font px 14
          (Locale.tr "custom.preview_title") (tr, tg, tb);
        draw_text preview_body_font px 48
          (Locale.tr "custom.preview_body") (tr, tg, tb);
        (* 强调色按钮与强调线 *)
        let btn_w = 88 and btn_h = 28 and btn_y = 80 in
        fill (ar, ag, ab) px btn_y btn_w btn_h;
        let button_fg =
          if rgb_is_dark (ar, ag, ab) then (255, 255, 255) else (24, 24, 24)
        in
        let button_text = Locale.tr "custom.preview_button" in
        let (tw, th) =
          match Tsdl_ttf.Ttf.size_utf8 preview_body_font.Engine.ttf button_text with
          | Ok (w, h) -> (w, h)
          | Error _ -> (0, 0)
        in
        draw_text preview_body_font
          (px + max 4 ((btn_w - tw) / 2))
          (btn_y + max 2 ((btn_h - th) / 2))
          button_text button_fg;
        fill (ar, ag, ab) px 122 72 3;
        (* 底部状态栏同样使用侧栏背景色 *)
        let status_y = preview_h - 20 in
        fill (sr, sg, sb) 0 status_y content_w 20;
        fill line_color 0 status_y content_w 1;
        draw_text preview_body_font 10 (status_y + 2)
          (Locale.tr "custom.preview_status") (tr, tg, tb);
        (* 预览边框 *)
        ignore (Tsdl.Sdl.set_render_draw_color renderer or_ og ob 255);
        let border = Tsdl.Sdl.Rect.create ~x:0 ~y:0 ~w:content_w ~h:preview_h in
        ignore (Tsdl.Sdl.render_draw_rect renderer (Some border))
      );
    Sdl_area.update preview_area;
    Widget.update preview_widget
  in
  let bg_sw, bg_sw_room = make_swatch custom.Styles.bg_color in
  let text_sw, text_sw_room = make_swatch custom.Styles.text_color in
  let side_sw, side_sw_room = make_swatch custom.Styles.sidebar_bg in
  let accent_sw, accent_sw_room = make_swatch custom.Styles.accent_color in
  let make_color_input initial target_ref swatch =
    make_input
      ~on_change:(fun inp ->
        match parse_hex_color (Input_field.get_text inp) with
        | Some rgb ->
            target_ref := rgb;
            set_swatch swatch rgb;
            render_preview ();
            clear_error ()
        | None -> ())
      initial
  in
  let name_in, name_room =
    make_input ~max_chars:40 ~width:(input_w + swatch_w + 10)
      ~on_change:(fun _ -> clear_error ()) initial_name
  in
  let bg_in, bg_room =
    make_color_input (hex_of_rgb custom.Styles.bg_color) bg_rgb_ref bg_sw
  in
  let text_in, text_room =
    make_color_input (hex_of_rgb custom.Styles.text_color) text_rgb_ref text_sw
  in
  let side_in, side_room =
    make_color_input (hex_of_rgb custom.Styles.sidebar_bg) side_rgb_ref side_sw
  in
  let accent_in, accent_room =
    make_color_input (hex_of_rgb custom.Styles.accent_color) accent_rgb_ref accent_sw
  in
  render_preview ();
  let make_label key =
    Layout.resident ~w:label_w ~h:30
      (Widget.label ~size:14 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr key))
  in
  let make_row key input_room swatch_room =
    Layout.flat ~name:"custom_color_row" ~sep:10 ~margins:0 ~align:Draw.Min
      [make_label key; input_room; swatch_room]
  in
  let name_row =
    Layout.flat ~name:"custom_name_row" ~sep:10 ~margins:0 ~align:Draw.Min
      [make_label "custom.name"; name_room]
  in
  let rows = [
    name_row;
    make_row "custom.bg" bg_room bg_sw_room;
    make_row "custom.text" text_room text_sw_room;
    make_row "custom.sidebar" side_room side_sw_room;
    make_row "custom.accent" accent_room accent_sw_room;
  ] in
  (* ── 色盘选色 ── *)
  let picker_pair_ref : (Layout.t * Layout.t) option ref = ref None in
  let picker_bounds_ref : (int * int * int * int) option ref = ref None in
  let picker_target_ref = ref Custom_bg in
  let close_picker () =
    (match !picker_pair_ref with
     | Some (popup, screen) ->
         Layout.hide ~duration:0 popup;
         Layout.hide ~duration:0 screen
     | None -> ());
    picker_bounds_ref := None
  in
  let palette_colors = color_palette in
  let palette_cols = 10 in
  let cell = 24 in
  let gap = 4 in
  let palette_rows = Array.length palette_colors / palette_cols in
  let palette_w = palette_cols * cell + (palette_cols - 1) * gap in
  let palette_h = palette_rows * cell + (palette_rows - 1) * gap in
  let apply_palette_color target rgb =
    let inp =
      match target with
      | Custom_bg -> bg_in
      | Custom_text -> text_in
      | Custom_sidebar -> side_in
      | Custom_accent -> accent_in
    in
    close_picker ();
    Input_field.set_text inp (hex_of_rgb rgb)
  in
  let build_picker_popup () : Layout.t =
    let grid_widget =
      Widget.sdl_area ~w:palette_w ~h:palette_h
        ~style:(Style.of_bg (Style.opaque_bg c.dc_card)) ()
    in
    let grid_area = Widget.get_sdl_area grid_widget in
    let grid_room = Layout.resident ~w:palette_w ~h:palette_h grid_widget in
    let (lr, lg, lb) = c.dc_line in
    Sdl_area.clear grid_area;
    Sdl_area.add grid_area ~name:"palette" (fun renderer ->
        Array.iteri (fun i (r, g, b) ->
            let col = i mod palette_cols in
            let row = i / palette_cols in
            let x = col * (cell + gap) in
            let y = row * (cell + gap) in
            let rect = Tsdl.Sdl.Rect.create ~x ~y ~w:cell ~h:cell in
            ignore (Tsdl.Sdl.set_render_draw_color renderer r g b 255);
            ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect));
            ignore (Tsdl.Sdl.set_render_draw_color renderer lr lg lb 255);
            ignore (Tsdl.Sdl.render_draw_rect renderer (Some rect))
          ) palette_colors);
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
             let col = x / (cell + gap) in
             let row = y / (cell + gap) in
             let rx = x - col * (cell + gap) in
             let ry = y - row * (cell + gap) in
             if col >= 0 && col < palette_cols
                && row >= 0 && row < palette_rows
                && rx < cell && ry < cell then begin
               let idx = row * palette_cols + col in
               if idx < Array.length palette_colors then
                 apply_palette_color !picker_target_ref palette_colors.(idx)
             end
           end)
         Trigger.buttons_down);
    let title_room =
      Layout.resident ~w:(palette_w - 74) ~h:26
        (Widget.label ~size:14 ~align:Draw.Min
           ~fg:(Draw.opaque c.dc_text) (Locale.tr "custom.palette_title"))
    in
    let close_btn =
      make_dialog_button ~w:66 ~h:24 ~text:(Locale.tr "font.close")
        ~primary:false ~action:(fun () -> close_picker ())
    in
    let header =
      Layout.flat ~name:"picker_header" ~sep:8 ~margins:0 ~align:Draw.Min
        [title_room; close_btn]
    in
    Layout.tower ~name:"theme_color_picker" ~sep:8 ~hmargin:12 ~vmargin:10
      ~align:Draw.Min ~background:(dialog_card_background c) [
      header; grid_room;
    ]
  in
  let ensure_picker () =
    match !picker_pair_ref with
    | Some pair -> Some pair
    | None ->
        (match !root_layout_ref with
         | None -> None
         | Some root ->
             let popup = build_picker_popup () in
             let screen = Popup.attach ~show:false root popup in
             Layout.disable_resize popup;
             let screen_widget = Layout.widget screen in
             Widget.add_connection screen_widget
               (Widget.connect_main screen_widget screen_widget
                  (fun _ _ ev ->
                    let kind = Trigger.event_kind ev in
                    let button =
                      if kind = `Mouse_button_down
                      then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
                      else 0
                    in
                    if kind = `Finger_down || button = 1 then begin
                      let x, y =
                        try Mouse.pointer_pos ev with _ -> Mouse.pos ()
                      in
                      match !picker_bounds_ref with
                      | Some (bx, by, bw, bh)
                        when x >= bx && x <= bx + bw && y >= by && y <= by + bh -> ()
                      | Some _ -> close_picker ()
                      | None -> ()
                    end)
                  Trigger.buttons_down);
             let pair = (popup, screen) in
             picker_pair_ref := Some pair;
             Some pair)
  in
  let open_picker target =
    Input_field.clear_active ();
    match ensure_picker () with
    | None -> ()
    | Some (popup, screen) ->
        close_picker ();
        picker_target_ref := target;
        Layout.show ~duration:0 screen;
        Layout.show ~duration:0 popup;
        (match !root_layout_ref with
         | Some root ->
             let rw = Layout.width root in
             let rh = Layout.height root in
             let pw = Layout.width popup in
             let ph = Layout.height popup in
             let px = max 8 ((rw - pw) / 2) in
             let py = max 8 ((rh - ph) / 2) in
             Layout.setx popup px;
             Layout.sety popup py;
             picker_bounds_ref := Some (px, py, pw, ph);
             (try Bogue__B_layout.update_current_geom (Obj.magic popup) with _ -> ())
         | None -> ())
  in
  let connect_swatch target sw =
    Widget.add_connection sw
      (Widget.connect_main sw sw
         (fun _ _ ev ->
           let kind = Trigger.event_kind ev in
           let button =
             if kind = `Mouse_button_down
             then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
             else 0
           in
           if kind = `Finger_down || button = 1 then open_picker target)
         Trigger.buttons_down)
  in
  connect_swatch Custom_bg bg_sw;
  connect_swatch Custom_text text_sw;
  connect_swatch Custom_sidebar side_sw;
  connect_swatch Custom_accent accent_sw;
  let destroy_picker () =
    close_picker ();
    (match !picker_pair_ref, !root_layout_ref with
     | Some (popup, screen), Some root ->
         (try
            let rooms = Layout.get_rooms root in
            let same_room a b =
              Bogue__B_layout.equal
                (Obj.magic a : Bogue__B_layout.room)
                (Obj.magic b : Bogue__B_layout.room)
            in
            let kept =
              List.filter (fun r ->
                  not (same_room r popup) && not (same_room r screen)) rooms
            in
            Layout.set_rooms root ~sync:false kept
          with _ -> ())
     | _ -> ());
    picker_pair_ref := None
  in
  let on_ok () =
    let name = String.trim (Input_field.get_text name_in) in
    if name = "" then begin
      Widget.set_text error_label (Locale.tr "custom.error_name");
      Widget.update error_label
    end else
      match parse_hex_color (Input_field.get_text bg_in),
            parse_hex_color (Input_field.get_text text_in),
            parse_hex_color (Input_field.get_text side_in),
            parse_hex_color (Input_field.get_text accent_in) with
      | Some bg, Some text, Some side, Some accent ->
          let th : Styles.theme =
            { Styles.bg_color = bg;
              text_color = text;
              accent_color = accent;
              sidebar_bg = side;
              statusbar_bg = side;
              highlight_colors =
                (Styles.get_custom_theme ()).Styles.highlight_colors }
          in
          let entry = Styles.upsert_custom_theme ~name th in
          save_theme_file ~name:entry.Styles.ct_name entry.Styles.ct_theme;
          (match !db_ref with
           | Some db -> save_custom_themes db
           | None -> ());
          close_modal ();
          h_set_theme_now `Custom
      | _ ->
          Widget.set_text error_label (Locale.tr "custom.error");
          Widget.update error_label
  in
  let on_import () =
    close_modal ();
    File_dialog.open_theme_dialog
      ~theme:(current_theme_mode ())
      ~initial_dir:(custom_theme_file_dir ())
      ~on_open:(fun path ->
        match read_theme_file path with
        | Some (name, th) ->
            let entry = Styles.upsert_custom_theme ~name th in
            save_theme_file ~name:entry.Styles.ct_name entry.Styles.ct_theme;
            (match !db_ref with
             | Some db -> save_custom_themes db
             | None -> ());
            h_set_theme_now `Custom
        | None ->
            show_info_dialog (Locale.tr "custom.import_error"))
      ()
  in
  let import_btn =
    make_dialog_button ~w:86 ~h:30 ~text:(Locale.tr "custom.import")
      ~primary:false ~action:on_import
  in
  let ok_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "custom.ok")
      ~primary:true ~action:on_ok
  in
  let cancel_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "custom.cancel")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"custom_footer" ~sep:8 ~margins:0 [
      import_btn;
      Layout.empty ~w:(content_w - 86 - 96 - 96 - 24) ~h:30 ();
      cancel_btn;
      ok_btn;
    ]
  in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:18 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "custom.title"))
  in
  let hint =
    Layout.resident ~w:content_w ~h:20
      (Widget.label ~size:12 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_muted) (Locale.tr "custom.hint"))
  in
  let error_room =
    Layout.resident ~w:content_w ~h:20 error_label
  in
  let popup =
    Layout.tower ~name:"custom_theme_popup" ~sep:10 ~hmargin:20 ~vmargin:16
      ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      dialog_separator ~w:content_w ~color:c.dc_line;
      hint;
      preview_room;
      Layout.tower ~name:"custom_rows" ~sep:8 ~margins:0 rows;
      error_room;
      footer;
    ]
  in
  show_modal ~on_close:destroy_picker popup

let select_custom_theme (id : int) =
  match Styles.find_custom_theme id with
  | Some _ ->
      Styles.set_active_custom_theme id;
      h_set_theme_now `Custom
  | None -> ()

(** 管理/删除自定义主题视图：仅列出用户创建的自定义主题，默认主题不可删除 *)
let show_manage_custom_themes_dialog () =
  let open Bogue in
  let c = dialog_colors () in
  let content_w = 420 in
  let themes = Styles.get_custom_themes () in
  let rows =
    if themes = [] then
      [ Layout.resident ~w:content_w ~h:60
          (Widget.label ~size:13 ~align:Draw.Min
             ~fg:(Draw.opaque c.dc_muted) (Locale.tr "manage.empty")) ]
    else
      List.map (fun (e : Styles.custom_theme_entry) ->
        let lbl =
          Layout.resident ~w:(content_w - 90) ~h:32
            (Widget.label ~size:14 ~align:Draw.Min
               ~fg:(Draw.opaque c.dc_text) e.Styles.ct_name)
        in
        let del_btn =
          make_dialog_button ~w:78 ~h:28
            ~text:(Locale.tr "manage.delete") ~primary:false
            ~action:(fun () ->
              let was_active =
                Styles.get_active_custom_id () = Some e.Styles.ct_id
              in
              ignore (Styles.delete_custom_theme e.Styles.ct_id);
              delete_theme_file e.Styles.ct_name;
              (match !db_ref with
               | Some db -> save_custom_themes db
               | None -> ());
              close_modal ();
              if was_active && current_theme_mode () = `Custom then
                h_set_theme_now `Light
              else
                h_do_refresh_menubar ())
        in
        Layout.flat ~name:"manage_row" ~sep:10 ~margins:0 ~align:Draw.Center
          [lbl; del_btn]
      ) themes
  in
  let content = Layout.tower ~name:"manage_list" ~sep:6 ~margins:4 rows in
  let clip_h = min 300 (max 80 (List.length rows * 40)) in
  let clip =
    Layout.make_clip ~w:content_w ~h:clip_h ~scrollbar:(List.length rows > 6)
      content
  in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:18 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "manage.title"))
  in
  let close_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "manage.close")
      ~primary:true ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"manage_footer" ~sep:0 ~margins:0 [
      Layout.empty ~w:(content_w - 96) ~h:30 ();
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"manage_custom_popup" ~sep:10 ~hmargin:20 ~vmargin:16
      ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      dialog_separator ~w:content_w ~color:c.dc_line;
      clip;
      footer;
    ]
  in
  show_modal popup
