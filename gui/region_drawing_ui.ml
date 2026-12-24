(** 固定版式区域框选批注与图形标注弹窗：区域笔记创建/翻译/改色/删除、画笔/箭头/矩形/图章操作弹窗。 *)

open Runtime_state
open Drawing_annotations
open Ui_dialogs
open Ui_colors
open Translate_ui
open Notes_panel

type host = {
  h_apply_highlight_color : int -> int -> int -> Db.highlight option -> string -> unit;
  h_current_book_id : unit -> string;
  h_current_highlight_color : unit -> string;
  h_custom_highlight_color : unit -> string;
  h_custom_highlight_rgb : unit -> int * int * int;
  h_delete_note_by_id : int -> unit;
  h_palette_button_palette : int * int * int -> (int * int * int) * (int * int * int) * (int * int * int) * (int * int * int);
  h_refresh_annotations : unit -> unit;
  h_refresh_page_notes : unit -> unit;
  h_remember_custom_highlight_color : string -> string;
  h_render_cur : unit -> unit;
  h_render_underlines_only : unit -> unit;
  h_reset_selection : unit -> unit;
}

let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () = match !host_ref with Some h -> h | None -> failwith "region drawing host not initialized"
let h_apply_highlight_color a0 a1 a2 a3 a4 = (get_host ()).h_apply_highlight_color a0 a1 a2 a3 a4
let h_current_book_id () = (get_host ()).h_current_book_id ()
let h_current_highlight_color () = (get_host ()).h_current_highlight_color ()
let h_custom_highlight_color () = (get_host ()).h_custom_highlight_color ()
let h_custom_highlight_rgb () = (get_host ()).h_custom_highlight_rgb ()
let h_delete_note_by_id a0 = (get_host ()).h_delete_note_by_id a0
let h_palette_button_palette a0 = (get_host ()).h_palette_button_palette a0
let h_refresh_annotations () = (get_host ()).h_refresh_annotations ()
let h_refresh_page_notes () = (get_host ()).h_refresh_page_notes ()
let h_remember_custom_highlight_color a0 = (get_host ()).h_remember_custom_highlight_color a0
let h_render_cur () = (get_host ()).h_render_cur ()
let h_render_underlines_only () = (get_host ()).h_render_underlines_only ()
let h_reset_selection () = (get_host ()).h_reset_selection ()

(** ── 固定版式区域框选批注：区域笔记创建、区域文本翻译与操作弹窗 ── *)

let normalize_region (x0, y0, x1, y1) =
  let cl v = max 0.0 (min 1.0 v) in
  (cl (min x0 x1), cl (min y0 y1), cl (max x0 x1), cl (max y0 y1))

let fixed_region_text_request (page_idx : int) (x0 : float) (y0 : float)
    (x1 : float) (y1 : float) : string =
  match !kernel_ref with
  | Some kernel ->
      let req =
        Printf.sprintf "get_fixed_region_text:%d:%.6f:%.6f:%.6f:%.6f"
          (page_idx + 1) x0 y0 x1 y1
      in
      (match Kernel.request kernel "Reader" req with
       | Some s -> String.trim s
       | None -> "")
  | None -> ""

let create_blank_region_note ~page_idx ~x0 ~y0 ~x1 ~y1 ~color : bool =
  let x0, y0, x1, y1 = normalize_region (x0, y0, x1, y1) in
  match !db_ref with
  | Some db when h_current_book_id () <> "" ->
      if x1 -. x0 < 0.005 || y1 -. y0 < 0.005 then false
      else
        (try
           let nid =
             Db.add_region_note db (h_current_book_id ()) (page_idx + 1)
               page_idx x0 y0 x1 y1 color ""
           in
           if nid < 0 then false
           else begin
             h_reset_selection ();
             Hashtbl.remove collapsed_note_ids nid;
             h_refresh_page_notes ();
             editing_note_id := Some nid;
             new_note_editing_id := Some nid;
             note_edit_draft := None;
             focused_note_id := Some nid;
             focused_highlight_id := None;
             scroll_to_focused_ref := true;
             !ensure_notes_visible_ref ();
             h_render_underlines_only ();
             !refresh_notes_ref ();
             true
           end
         with _ -> false)
  | _ -> false

let save_region_translation_note ~page_idx ~x0 ~y0 ~x1 ~y1 ~color
    ~(existing_id : int option) (translated : string) : bool =
  let x0, y0, x1, y1 = normalize_region (x0, y0, x1, y1) in
  match !db_ref with
  | Some db when h_current_book_id () <> "" ->
      let ok = ref false in
      (match existing_id with
       | Some nid ->
           (try
              let existing =
                List.find_opt (fun (n : Db.note) -> n.Db.n_id = nid)
                  !all_notes_ref
              in
              let old_content =
                match existing with
                | Some n -> String.trim n.Db.n_content
                | None -> ""
              in
              let content =
                if old_content = "" then translated
                else if old_content = translated then old_content
                else old_content ^ "\n\n" ^ translated
              in
              Db.update_note db nid content;
              Hashtbl.remove collapsed_note_ids nid;
              focused_note_id := Some nid;
              focused_highlight_id := None;
              scroll_to_focused_ref := true;
              ok := true
            with _ -> ())
       | None ->
           (try
              let nid =
                Db.add_region_note db (h_current_book_id ()) (page_idx + 1)
                  page_idx x0 y0 x1 y1 color translated
              in
              if nid >= 0 then begin
                Hashtbl.remove collapsed_note_ids nid;
                focused_note_id := Some nid;
                focused_highlight_id := None;
                scroll_to_focused_ref := true;
                ok := true
              end
            with _ -> ()));
      if !ok then begin
        !ensure_notes_visible_ref ();
        h_refresh_page_notes ();
        h_render_underlines_only ();
        !refresh_notes_ref ()
      end;
      !ok
  | _ -> false

(** 更新已有区域批注的矩形坐标（拖动移动/缩放边角），刷新页面叠加层与笔记栏 *)
let commit_region_geometry (note_id : int) (x0 : float) (y0 : float)
    (x1 : float) (y1 : float) : unit =
  let x0, y0, x1, y1 = normalize_region (x0, y0, x1, y1) in
  match !db_ref with
  | Some db ->
      (try
         Db.update_note_region db note_id x0 y0 x1 y1;
         h_refresh_page_notes ();
         h_render_cur ();
         !refresh_notes_ref ()
       with e ->
         Printf.eprintf "[Region] move/resize failed: %s\n%!"
           (Printexc.to_string e))
  | None -> ()

(** 通用色盘弹窗：10×6 配色网格单击选色，或输入 #RRGGBB 自定义颜色。
    grid_click_applies=true 时点击色块立即应用并关闭（文字高亮）；
    为 false 时点击色块只选中并预览，需点「应用」后才关闭回调（区域批注）。
    高亮颜色与区域批注颜色共用；确认后关闭弹窗并回调 on_pick，
    取消、Esc 或点击弹窗外关闭时回调 on_cancel。 *)
let show_color_palette_dialog
    ~(grid_click_applies : bool)
    ~(initial_hex : string)
    ~(title : string)
    ~(hint : string)
    ~(on_cancel : unit -> unit)
    ~(on_pick : custom:bool -> string -> unit) : unit =
  let open Bogue in
  let c = dialog_colors () in
  let initial_rgb =
    match parse_hex_color initial_hex with
    | Some rgb -> rgb
    | None -> (255, 224, 102)
  in
  let palette_cols = 10 in
  let cell = 26 in
  let gap = 4 in
  let palette_rows = Array.length color_palette / palette_cols in
  let palette_w = palette_cols * cell + (palette_cols - 1) * gap in
  let palette_h = palette_rows * cell + (palette_rows - 1) * gap in
  let content_w = palette_w in
  let input_w = content_w - 70 - 10 - 30 - 10 in
  let resolved = ref false in
  let selected_idx = ref None in
  let (ir, ig, ib) = initial_rgb in
  Array.iteri (fun i (r, g, b) ->
      if r = ir && g = ig && b = ib then selected_idx := Some i
    ) color_palette;
  let selected_custom = ref true in
  let update_grid_selection : (unit -> unit) ref = ref (fun () -> ()) in
  let finish ~(custom : bool) (color : string) =
    resolved := true;
    Input_field.clear_active ();
    close_modal ();
    on_pick ~custom color
  in
  let error_label =
    Widget.label ~size:12 ~align:Draw.Min
      ~fg:(Draw.opaque (if rgb_is_dark c.dc_card then (255, 140, 130)
                         else (190, 60, 50))) ""
  in
  let clear_error () =
    Widget.set_text error_label "";
    Widget.update error_label
  in
  let preview_box =
    Widget.box ~w:30 ~h:30
      ~style:(Style.of_bg (Style.opaque_bg initial_rgb)) ()
  in
  let set_preview rgb =
    Box.set_style (Widget.get_box preview_box)
      (Style.of_bg (Style.opaque_bg rgb));
    Widget.update preview_box
  in
  let input_ref : Input_field.t option ref = ref None in
  let submit () =
    match !input_ref with
    | None -> ()
    | Some inp ->
        (match parse_hex_color (Input_field.get_text inp) with
         | Some rgb ->
             clear_error ();
             finish ~custom:!selected_custom (hex_of_rgb rgb)
         | None ->
             Widget.set_text error_label (Locale.tr "highlight.palette_error");
             Widget.update error_label)
  in
  let input =
    Input_field.create ~font_size:14 ~width:input_w ~height:30
      ~prompt:"#RRGGBB" ~max_chars:7
      ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text ~prompt_rgb:c.dc_muted
      ~border_rgb:c.dc_input_border
      ~on_change:(fun i ->
        match parse_hex_color (Input_field.get_text i) with
        | Some ((rr, gg, bb) as rgb) ->
            set_preview rgb;
            clear_error ();
            selected_custom := true;
            let found = ref None in
            Array.iteri (fun idx (r, g, b) ->
                if r = rr && g = gg && b = bb then found := Some idx
              ) color_palette;
            selected_idx := !found;
            !update_grid_selection ()
        | None -> ())
      initial_hex
  in
  input_ref := Some input;
  let input_widget = Input_field.widget input in
  Widget.add_connection input_widget
    (Widget.connect_main input_widget input_widget
       (fun _ _ ev ->
         if Trigger.event_kind ev = `Key_down then begin
           let key = Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.keyboard_keycode in
           if key = Tsdl.Sdl.K.return || key = Tsdl.Sdl.K.kp_enter then submit ()
         end)
       [Trigger.key_down]);
  let input_room =
    match Input_field.layout input with
    | Some r -> r
    | None -> Layout.empty ~w:input_w ~h:30 ()
  in
  let grid_widget =
    Widget.sdl_area ~w:palette_w ~h:palette_h
      ~style:(Style.of_bg (Style.opaque_bg c.dc_card)) ()
  in
  let grid_area = Widget.get_sdl_area grid_widget in
  update_grid_selection := (fun () -> Sdl_area.update grid_area);
  let grid_room = Layout.resident ~w:palette_w ~h:palette_h grid_widget in
  let (lr, lg, lb) = c.dc_line in
  let (ar, ag, ab) = c.dc_accent in
  Sdl_area.clear grid_area;
  Sdl_area.add grid_area ~name:"highlight_palette" (fun renderer ->
      Array.iteri (fun i (r, g, b) ->
          let col = i mod palette_cols in
          let row = i / palette_cols in
          let x = col * (cell + gap) in
          let y = row * (cell + gap) in
          let rect = Tsdl.Sdl.Rect.create ~x ~y ~w:cell ~h:cell in
          ignore (Tsdl.Sdl.set_render_draw_color renderer r g b 255);
          ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect));
          ignore (Tsdl.Sdl.set_render_draw_color renderer lr lg lb 255);
          ignore (Tsdl.Sdl.render_draw_rect renderer (Some rect));
          (match !selected_idx with
           | Some sel when sel = i ->
               ignore (Tsdl.Sdl.set_render_draw_color renderer ar ag ab 255);
               ignore (Tsdl.Sdl.render_draw_rect renderer (Some rect));
               let inner =
                 Tsdl.Sdl.Rect.create ~x:(x + 1) ~y:(y + 1)
                   ~w:(cell - 2) ~h:(cell - 2)
               in
               ignore (Tsdl.Sdl.render_draw_rect renderer (Some inner))
           | _ -> ())
        ) color_palette);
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
             if idx < Array.length color_palette then begin
               let hex = hex_of_rgb color_palette.(idx) in
               if grid_click_applies then
                 finish ~custom:false hex
               else begin
                 selected_idx := Some idx;
                 set_preview color_palette.(idx);
                 clear_error ();
                 (match !input_ref with
                  | Some inp when Input_field.get_text inp <> hex ->
                      Input_field.set_text inp hex
                  | _ -> ());
                 selected_custom := false;
                 Sdl_area.update grid_area
               end
             end
           end
         end)
       Trigger.buttons_down);
  let title_room =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) title)
  in
  let hint_rooms =
    wrapped_label_rooms ~w:content_w ~size:12 ~line_h:18
      ~fg:c.dc_muted hint
  in
  let hex_label =
    Layout.resident ~w:70 ~h:30
      (Widget.label ~size:13 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text)
         (Locale.tr "highlight.palette_custom"))
  in
  let swatch_room = Layout.resident ~w:30 ~h:30 preview_box in
  let hex_row =
    Layout.flat ~name:"highlight_hex_row" ~sep:10 ~margins:0 ~align:Draw.Center
      [hex_label; input_room; swatch_room]
  in
  let cancel_btn =
    make_dialog_button ~w:88 ~h:30
      ~text:(Locale.tr "custom.cancel") ~primary:false
      ~action:(fun () -> close_modal ())
  in
  let apply_btn =
    make_dialog_button ~w:88 ~h:30
      ~text:(Locale.tr "highlight.palette_apply") ~primary:true
      ~action:(fun () -> submit ())
  in
  let footer =
    Layout.flat ~name:"highlight_palette_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(content_w - 88 - 8 - 88) ~h:30 ();
      cancel_btn;
      apply_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"highlight_palette_popup" ~sep:8 ~hmargin:16 ~vmargin:12
      ~align:Draw.Min ~background:(dialog_card_background c)
      (title_room :: hint_rooms
       @ [dialog_separator ~w:content_w ~color:c.dc_line;
          grid_room;
          hex_row;
          Layout.resident ~w:content_w ~h:18 error_label;
          footer])
  in
  show_modal
    ~on_close:(fun () -> if not !resolved then on_cancel ())
    popup;
  Sync.push (fun () -> (try Input_field.focus input with _ -> ()))

(** 区域框选操作弹窗：新建区域笔记 / 编辑已有区域笔记 / 翻译区域文本 /
    重新选择颜色（与文字高亮一致的 6 个预设色块 + 末尾「...」自定义色按钮）/ 删除 *)
let rec show_region_action_dialog ~(page_idx : int) ~x0 ~y0 ~x1 ~y1
    ~(color : string) ~(existing : Db.note option) : unit =
  let open Bogue in
  let c = dialog_colors () in
  let x0, y0, x1, y1 = normalize_region (x0, y0, x1, y1) in
  let content_w = 260 in
  let normalize_color s =
    match normalize_highlight_color s with
    | Some v -> v
    | None -> h_current_highlight_color ()
  in
  let initial_color = normalize_color color in
  let color_ref = ref initial_color in
  let persisted_color_ref = ref initial_color in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:16 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "region.title"))
  in
  let subtitle =
    Layout.resident ~w:content_w ~h:18
      (Widget.label ~size:11 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_muted) (note_page_label (page_idx + 1)))
  in
  let update_existing_color (norm : string) =
    match existing with
    | Some n when !persisted_color_ref <> norm ->
        persisted_color_ref := norm;
        (match !db_ref with
         | Some db when h_current_book_id () <> "" ->
             (try
                Db.update_note_region_color db n.Db.n_id norm;
                h_refresh_page_notes ();
                h_render_cur ();
                !refresh_notes_ref ()
              with e ->
                Printf.eprintf "[Region] color update failed: %s\n%!"
                  (Printexc.to_string e))
         | _ -> ())
    | _ -> ()
  in
  let select_region_color (raw : string) =
    let norm = normalize_color raw in
    update_existing_color norm;
    let refreshed =
      match existing with
      | Some n ->
          List.find_opt (fun (x : Db.note) -> x.Db.n_id = n.Db.n_id)
            !all_notes_ref
      | None -> None
    in
    show_region_action_dialog ~page_idx ~x0 ~y0 ~x1 ~y1
      ~color:norm ~existing:refreshed
  in
  let custom_click_pending = ref false in
  let custom_click_last = ref 0.0 in
  let custom_click_gen = ref 0 in
  let custom_click_timeout : Timeout.t option ref = ref None in
  let cancel_custom_click () =
    incr custom_click_gen;
    (match !custom_click_timeout with
     | Some t -> Timeout.cancel t
     | None -> ());
    custom_click_timeout := None;
    custom_click_pending := false
  in
  let open_region_palette () =
    let current = !color_ref in
    close_modal ();
    show_color_palette_dialog ~grid_click_applies:false
      ~initial_hex:(hex_of_rgb (h_custom_highlight_rgb ()))
      ~title:(Locale.tr "region.palette_title")
      ~hint:(Locale.tr "highlight.palette_hint")
      ~on_cancel:(fun () ->
        show_region_action_dialog ~page_idx ~x0 ~y0 ~x1 ~y1
          ~color:current ~existing)
      ~on_pick:(fun ~custom hex ->
        ignore custom;
        (* 从区域颜色色盘选定颜色后，同步更新自定义色块背景与保存的自定义颜色 *)
        let chosen = h_remember_custom_highlight_color hex in
        select_region_color chosen)
  in
  let on_custom_click () =
    let now = Unix.gettimeofday () in
    if !custom_click_pending && now -. !custom_click_last <= 0.35 then begin
      cancel_custom_click ();
      open_region_palette ()
    end else begin
      cancel_custom_click ();
      custom_click_last := now;
      custom_click_pending := true;
      let gen = !custom_click_gen in
      custom_click_timeout :=
        Some (Timeout.add 360 (fun () ->
          if gen = !custom_click_gen && !custom_click_pending then begin
            custom_click_pending := false;
            custom_click_timeout := None;
            select_region_color (h_custom_highlight_color ())
          end))
    end
  in
  let make_swatch (hex : string) =
    let rgb =
      match parse_hex_color hex with
      | Some rgb -> rgb
      | None -> (255, 224, 102)
    in
    let selected = normalize_color hex = !color_ref in
    let border_line =
      Style.mk_line
        ~color:(Draw.opaque
                  (if selected then c.dc_accent else (110, 110, 110)))
        ~width:(if selected then 2 else 1) ()
    in
    let style =
      Style.create
        ~background:(Style.Solid (Draw.opaque rgb))
        ~border:(Style.mk_border border_line) ()
    in
    let box = Widget.box ~w:22 ~h:22 ~style () in
    Widget.on_click ~click:(fun _ -> select_region_color hex) box;
    Layout.resident ~w:22 ~h:22 box
  in
  let custom_btn =
    let custom_rgb = h_custom_highlight_rgb () in
    let (hover, press, border, fg) = h_palette_button_palette custom_rgb in
    let label =
      Label.create ~size:12 ~align:Draw.Center ~fg:(Draw.opaque fg) "..."
    in
    let btn =
      Widget.button ~kind:Button.Trigger ~label
        ~bg_off:(Style.opaque_bg custom_rgb)
        ~bg_on:(Style.opaque_bg press)
        ~bg_over:(Some (Style.opaque_bg hover))
        ~border_color:(Draw.opaque border)
        ~action:(fun _ -> on_custom_click ())
        "..."
    in
    Layout.resident ~w:22 ~h:22 btn
  in
  let color_row =
    Layout.flat ~name:"region_color_row" ~sep:4 ~hmargin:4 ~vmargin:2
      ~align:Draw.Center
      (List.map make_swatch highlight_palette @ [custom_btn])
  in
  let translate_action () =
    let chosen_color = !color_ref in
    close_modal ();
    let text = fixed_region_text_request page_idx x0 y0 x1 y1 in
    if String.trim text = "" then
      show_info_dialog (Locale.tr "region.no_text")
    else
      let existing_id =
        Option.map (fun (n : Db.note) -> n.Db.n_id) existing
      in
      start_translation_text ~text
        ~on_save:(fun translated ->
          save_region_translation_note ~page_idx ~x0 ~y0 ~x1 ~y1
            ~color:chosen_color ~existing_id translated)
  in
  let main_btn =
    match existing with
    | Some n ->
        make_dialog_button ~w:content_w ~h:32
          ~text:(Locale.tr "region.edit_note") ~primary:true
          ~action:(fun () ->
            close_modal ();
            let nid = n.Db.n_id in
            Hashtbl.remove collapsed_note_ids nid;
            editing_note_id := Some nid;
            new_note_editing_id := None;
            note_edit_draft := None;
            focused_note_id := Some nid;
            focused_highlight_id := None;
            scroll_to_focused_ref := true;
            !ensure_notes_visible_ref ();
            !refresh_notes_ref ())
    | None ->
        make_dialog_button ~w:content_w ~h:32
          ~text:(Locale.tr "region.add_note") ~primary:true
          ~action:(fun () ->
            let chosen_color = !color_ref in
            close_modal ();
            if not (create_blank_region_note ~page_idx ~x0 ~y0 ~x1 ~y1
                      ~color:chosen_color) then
              show_info_dialog (Locale.tr "region.add_failed"))
  in
  let translate_btn =
    make_dialog_button ~w:content_w ~h:32
      ~text:(Locale.tr "region.translate") ~primary:false
      ~action:translate_action
  in
  let delete_btns =
    match existing with
    | Some n ->
        [ make_dialog_button ~w:content_w ~h:32
            ~text:(Locale.tr "region.delete") ~primary:false
            ~action:(fun () ->
              close_modal ();
              h_delete_note_by_id n.Db.n_id) ]
    | None -> []
  in
  let cancel_btn =
    make_dialog_button ~w:content_w ~h:32
      ~text:(Locale.tr "region.cancel") ~primary:false
      ~action:(fun () -> close_modal ())
  in
  let popup =
    Layout.tower ~name:"region_action_popup" ~sep:6 ~hmargin:18 ~vmargin:14
      ~align:Draw.Center ~background:(dialog_card_background c)
      ([ title; subtitle;
         dialog_separator ~w:content_w ~color:c.dc_line;
         color_row;
         dialog_separator ~w:content_w ~color:c.dc_line;
         main_btn; translate_btn ]
       @ delete_btns @ [ cancel_btn ])
  in
  show_modal ~on_close:(fun () -> cancel_custom_click ()) popup

(** ── 图形标注的增删改与操作弹窗 ── *)

let create_drawing_annotation ~(page_idx : int) ~(kind : drawing_kind)
    ~(color : int * int * int) ~(width : float) : int option =
  match !db_ref with
  | Some db when h_current_book_id () <> "" ->
      (try
         let id =
           Db.add_annotation db (h_current_book_id ()) page_idx
             (drawing_kind_name kind) (hex_of_rgb color) width
             (drawing_kind_to_data kind)
         in
         h_refresh_annotations ();
         selected_drawing_id_ref := Some id;
         h_render_cur ();
         Some id
       with e ->
         Printf.eprintf "[Drawing] create failed: %s\n%!"
           (Printexc.to_string e);
         None)
  | _ -> None

let commit_drawing_geometry (annotation_id : int) (kind : drawing_kind) : unit =
  match !db_ref with
  | Some db ->
      (try
         Db.update_annotation_data db annotation_id (drawing_kind_to_data kind);
         h_refresh_annotations ();
         h_render_cur ()
       with e ->
         Printf.eprintf "[Drawing] update failed: %s\n%!"
           (Printexc.to_string e))
  | None -> ()

let update_drawing_color (annotation_id : int) (rgb : int * int * int) : unit =
  match !db_ref with
  | Some db ->
      (try
         Db.update_annotation_color db annotation_id (hex_of_rgb rgb);
         h_refresh_annotations ();
         h_render_cur ()
       with e ->
         Printf.eprintf "[Drawing] recolor failed: %s\n%!"
           (Printexc.to_string e))
  | None -> ()

let delete_drawing_annotation (annotation_id : int) : unit =
  match !db_ref with
  | Some db ->
      (try
         Db.delete_annotation db annotation_id;
         if !selected_drawing_id_ref = Some annotation_id then
           selected_drawing_id_ref := None;
         if !drawing_drag_id_ref = Some annotation_id then begin
           drawing_drag_id_ref := None;
           drawing_draft_ref := None
         end;
         h_refresh_annotations ();
         h_render_cur ()
       with e ->
         Printf.eprintf "[Drawing] delete failed: %s\n%!"
           (Printexc.to_string e))
  | None -> ()

let drawing_kind_label (kind : drawing_kind) : string =
  match kind with
  | Dk_ink _ -> Locale.tr "toolbar.pdf_ink"
  | Dk_arrow _ -> Locale.tr "toolbar.pdf_arrow"
  | Dk_rect _ -> Locale.tr "toolbar.pdf_rect"
  | Dk_stamp _ -> Locale.tr "toolbar.pdf_stamp"

let rec show_drawing_action_dialog (d : drawing_info) : unit =
  match d.di_id with
  | None -> ()
  | Some annotation_id ->
      let open Bogue in
      let c = dialog_colors () in
      let content_w = 240 in
      let title =
        Layout.resident ~w:content_w ~h:26
          (Widget.label ~size:16 ~align:Draw.Min
             ~fg:(Draw.opaque c.dc_text) (Locale.tr "drawing.title"))
      in
      let subtitle =
        Layout.resident ~w:content_w ~h:18
          (Widget.label ~size:11 ~align:Draw.Min
             ~fg:(Draw.opaque c.dc_muted)
             (drawing_kind_label d.di_kind))
      in
      let color_label =
        Layout.resident ~w:content_w ~h:20
          (Widget.label ~size:12 ~align:Draw.Min
             ~fg:(Draw.opaque c.dc_accent) (Locale.tr "drawing.color"))
      in
      let make_swatch (hex : string) =
        let rgb =
          match parse_hex_color hex with
          | Some rgb -> rgb
          | None -> default_drawing_color
        in
        let selected = d.di_color = rgb in
        let border_line =
          Style.mk_line
            ~color:(Draw.opaque
                      (if selected then c.dc_accent else (110, 110, 110)))
            ~width:(if selected then 2 else 1) ()
        in
        let style =
          Style.create
            ~background:(Style.Solid (Draw.opaque rgb))
            ~border:(Style.mk_border border_line) ()
        in
        let box = Widget.box ~w:22 ~h:22 ~style () in
        Widget.on_click ~click:(fun _ ->
            update_drawing_color annotation_id rgb;
            show_drawing_action_dialog { d with di_color = rgb }) box;
        Layout.resident ~w:22 ~h:22 box
      in
      let color_row =
        Layout.flat ~name:"drawing_color_row" ~sep:4 ~hmargin:4 ~vmargin:2
          ~align:Draw.Center (List.map make_swatch highlight_palette)
      in
      let delete_btn =
        make_dialog_button ~w:content_w ~h:32
          ~text:(Locale.tr "drawing.delete") ~primary:false
          ~action:(fun () ->
            close_modal ();
            delete_drawing_annotation annotation_id)
      in
      let close_btn =
        make_dialog_button ~w:content_w ~h:32
          ~text:(Locale.tr "drawing.close") ~primary:true
          ~action:(fun () -> close_modal ())
      in
      let popup =
        Layout.tower ~name:"drawing_action_popup" ~sep:6 ~hmargin:18 ~vmargin:14
          ~align:Draw.Center ~background:(dialog_card_background c) [
          title;
          subtitle;
          dialog_separator ~w:content_w ~color:c.dc_line;
          color_label;
          color_row;
          dialog_separator ~w:content_w ~color:c.dc_line;
          delete_btn;
          close_btn;
        ]
      in
      show_modal popup

let show_stamp_picker_dialog ~(page_idx : int) ~(x : float) ~(y : float) : unit =
  let open Bogue in
  let c = dialog_colors () in
  let content_w = 360 in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:16 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "stamp.title"))
  in
  let hint_lines =
    wrapped_label_rooms ~w:content_w ~size:11 ~line_h:17
      ~fg:c.dc_muted (Locale.tr "stamp.hint")
  in
  let hint =
    Layout.tower ~name:"stamp_hint" ~sep:2 ~margins:0
      ~align:Draw.Min hint_lines
  in
  let place (raw : string) =
    let text = String.trim raw in
    if text <> "" then begin
      close_modal ();
      let bound =
        match String.length text with
        | n when n > 24 -> String.sub text 0 24
        | _ -> text
      in
      ignore
        (create_drawing_annotation ~page_idx
           ~kind:(Dk_stamp (x, y, bound, stamp_default_size))
           ~color:default_drawing_color ~width:default_shape_width)
    end
  in
  let presets = [ "★"; "重要"; "已阅"; "?"; "!"; "OK"; "▲"; "●" ] in
  let btn_w = (content_w - 4) / 2 in
  let make_preset_btn text =
    make_dialog_button ~w:btn_w ~h:28 ~text ~primary:false
      ~action:(fun () -> place text)
  in
  let rec pair_rows = function
    | a :: b :: rest -> [ a; b ] :: pair_rows rest
    | [ a ] -> [ [ a ] ]
    | [] -> []
  in
  let preset_rows =
    List.map (fun pair ->
        Layout.flat ~name:"stamp_row" ~sep:4 ~margins:0
          (List.map make_preset_btn pair)) (pair_rows presets)
  in
  let preset_grid =
    Layout.tower ~name:"stamp_grid" ~sep:4 ~margins:0 ~align:Draw.Min
      preset_rows
  in
  let input_ref : Input_field.t option ref = ref None in
  let submit () =
    match !input_ref with
    | Some inp -> place (Input_field.get_text inp)
    | None -> ()
  in
  let input =
    Input_field.create ~font_size:13 ~width:(content_w - 92) ~height:30
      ~prompt:(Locale.tr "stamp.custom_prompt") ~max_chars:16
      ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text ~prompt_rgb:c.dc_muted
      ~border_rgb:c.dc_input_border
      ~on_submit:(fun _ -> submit ()) ""
  in
  input_ref := Some input;
  let input_widget = Input_field.widget input in
  Widget.add_connection input_widget
    (Widget.connect_main input_widget input_widget
       (fun _ _ ev ->
         if Trigger.event_kind ev = `Key_down then begin
           let key = Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.keyboard_keycode in
           if key = Tsdl.Sdl.K.return || key = Tsdl.Sdl.K.kp_enter then submit ()
         end)
       [Trigger.key_down]);
  let input_room =
    match Input_field.layout input with
    | Some r -> r
    | None -> Layout.empty ~w:(content_w - 92) ~h:30 ()
  in
  let place_btn =
    make_dialog_button ~w:84 ~h:30 ~text:(Locale.tr "stamp.place")
      ~primary:true ~action:(fun () -> submit ())
  in
  let custom_row =
    Layout.flat ~name:"stamp_custom_row" ~sep:8 ~margins:0
      [input_room; place_btn]
  in
  let cancel_btn =
    make_dialog_button ~w:88 ~h:30 ~text:(Locale.tr "stamp.cancel")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"stamp_footer" ~sep:0 ~margins:0 [
      Layout.empty ~w:(content_w - 88) ~h:30 ();
      cancel_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"stamp_picker_popup" ~sep:7 ~hmargin:18 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      hint;
      dialog_separator ~w:content_w ~color:c.dc_line;
      preset_grid;
      custom_row;
      footer;
    ]
  in
  show_modal popup;
  Sync.push (fun () -> (try Input_field.focus input with _ -> ()))

(** 高亮颜色弹窗：复用通用色盘弹窗；点击色块立即应用，或输入 #RRGGBB
    自定义颜色。已有高亮只更新颜色并保留当前样式；未高亮则创建背景高亮。 *)
let show_highlight_color_dialog (ch : int) (s : int) (e : int)
    (existing : Db.highlight option) : unit =
  let initial_hex = hex_of_rgb (h_custom_highlight_rgb ()) in
  show_color_palette_dialog ~grid_click_applies:false ~initial_hex
    ~title:(Locale.tr "highlight.palette_title")
    ~hint:(Locale.tr "highlight.palette_hint")
    ~on_cancel:(fun () -> ())
    ~on_pick:(fun ~custom color ->
      let chosen =
        if custom then h_remember_custom_highlight_color color else color
      in
      h_apply_highlight_color ch s e existing chosen)

let () = show_highlight_palette_ref := show_highlight_color_dialog

(** 导出当前书籍的全部高亮/笔记为 Markdown 文件（默认保存到书籍同目录，
    不可写时回退到应用数据目录 exports/） *)
