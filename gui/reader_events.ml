(** 阅读区事件安装：鼠标按下/拖动/释放、右键菜单触发、双击下划线、滚轮翻页/缩放、手形/框选/标注工具交互。 *)

open Runtime_state
open Fixed_layout
open Drawing_annotations
open Annotation_model
open Fixed_page_render
open Reader_geometry
open Reader_interaction
open Selection_menu
open Status_navigation
open Pdf_view_ops
open Ui_colors
open Region_drawing_ui
open Bogue

type host = {
  h_mouse_left_pressed : unit -> bool;
  h_reset_selection : unit -> unit;
  h_selected_text : int -> int -> int -> string;
  h_selection_range : unit -> (int * int * int) option;
  h_update_reader_cursor : unit -> unit;
}
let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () = match !host_ref with Some h -> h | None -> failwith "reader events host not initialized"
let h_mouse_left_pressed () = (get_host ()).h_mouse_left_pressed ()
let h_reset_selection () = (get_host ()).h_reset_selection ()
let h_selected_text a0 a1 a2 = (get_host ()).h_selected_text a0 a1 a2
let h_selection_range () = (get_host ()).h_selection_range ()
let h_update_reader_cursor () = (get_host ()).h_update_reader_cursor ()

let install (canvas : Engine.canvas) =
  let reader_widget = Engine.widget canvas in
  reader_widget_ref := Some reader_widget;
  h_update_reader_cursor ();
  Widget.add_connection reader_widget
    (Widget.connect_main reader_widget reader_widget
       (fun _ _ ev ->
         let kind = Trigger.event_kind ev in
         let mouse_down = (kind = `Mouse_button_down) in
         let button =
           if mouse_down
           then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
           else 0
         in
         if (not mouse_down) || button = 1 then begin
           let mx, my = Mouse.pointer_pos ev in
           stamp_pending_ref := None;
           if !fixed_mode_ref && !fixed_tool_ref = `Region then begin
             if mouse_down && button = 1 then begin
               select_mouse_down := false;
               sel_dragging := false;
               region_dragging := false;
               region_drag_note_id_ref := None;
               match fixed_page_point_at_window_pos mx my with
               | Some (idx, nx, ny) ->
                   h_reset_selection ();
                   region_dragging := true;
                   region_drag_page := idx;
                   region_drag_start_mx := mx;
                   region_drag_start_my := my;
                   region_drag_start_nx := nx;
                   region_drag_start_ny := ny;
                   (match region_hit_test idx nx ny with
                    | Some (n, mode) ->
                        let x0, y0, x1, y1 =
                          normalize_region (n.Db.n_region_x0, n.Db.n_region_y0,
                                            n.Db.n_region_x1, n.Db.n_region_y1)
                        in
                        let (cr, cg, cb) = note_region_rgb n in
                        region_drag_existing := Some n;
                        region_drag_mode_ref := mode;
                        region_drag_orig_rect := (x0, y0, x1, y1);
                        region_drag_note_id_ref := Some n.Db.n_id;
                        region_draft_ref :=
                          Some (idx, x0, y0, x1, y1, (cr, cg, cb))
                    | None ->
                        region_drag_existing := None;
                        region_drag_mode_ref := Region_drag_new;
                        region_drag_orig_rect := (nx, ny, nx, ny);
                        let (cr, cg, cb) = current_highlight_rgb () in
                        region_draft_ref :=
                          Some (idx, nx, ny, nx, ny, (cr, cg, cb)));
                   render_cur ()
               | None -> ()
             end
           end else if !fixed_mode_ref
                       && (fixed_drawing_tool () <> None
                           || !fixed_tool_ref = `Select) then begin
             if mouse_down && button = 1 then begin
               let tool = fixed_drawing_tool () in
               match fixed_page_point_at_window_pos mx my with
               | Some (idx, nx, ny) ->
                   (match drawing_hit_test idx nx ny with
                    | Some (d, mode) ->
                        start_existing_drawing_drag d mode idx nx ny mx my
                    | None ->
                        (match tool with
                         | Some `Ink ->
                             start_new_drawing_drag `Ink idx nx ny mx my
                         | Some `Arrow ->
                             start_new_drawing_drag `Arrow idx nx ny mx my
                         | Some `Rect ->
                             start_new_drawing_drag `Rect idx nx ny mx my
                         | Some `Stamp ->
                             h_reset_selection ();
                             select_mouse_down := false;
                             sel_dragging := false;
                             stamp_pending_ref := Some (idx, nx, ny)
                         | None -> start_text_selection ev mx my))
               | None ->
                   (match tool with
                    | Some _ -> ()
                    | None -> start_text_selection ev mx my)
             end
           end else if !fixed_mode_ref && !fixed_tool_ref = `Hand then begin
             if mouse_down && button = 1 then begin
               h_reset_selection ();
               select_mouse_down := false;
               fixed_hand_dragging := true;
               fixed_hand_start_mx := mx;
               fixed_hand_start_my := my;
               fixed_hand_start_pan_x := !fixed_pan_x_ref;
               fixed_hand_start_pan_y := !fixed_pan_y_ref;
               fixed_hand_start_scroll := !continuous_scroll_ref;
               last_reader_click := None
             end
           end else begin
             start_text_selection ev mx my
           end
         end)
       Trigger.buttons_down);
  Widget.add_connection reader_widget
    (Widget.connect_main reader_widget reader_widget
       (fun _ _ ev ->
         let mx, my = Mouse.pointer_pos ev in
         if !drawing_dragging then begin
           if h_mouse_left_pressed () then begin
             match fixed_page_point_at_window_pos mx my with
             | Some (idx, nx, ny) when idx = !drawing_drag_page ->
                 if !drawing_drag_is_new then begin
                   match !drawing_drag_new_kind, !drawing_draft_ref with
                   | Some `Ink, Some d ->
                       (match d.di_kind with
                        | Dk_ink pts ->
                            let add =
                              match pts with
                              | [] -> true
                              | (lx, ly) :: _ ->
                                  let dx = nx -. lx and dy = ny -. ly in
                                  sqrt (dx *. dx +. dy *. dy) > 0.0025
                            in
                            if add && List.length pts < 5000 then begin
                              drawing_draft_ref :=
                                Some { d with di_kind = Dk_ink ((nx, ny) :: pts) };
                              throttle_render ()
                            end
                        | _ -> ())
                   | Some `Arrow, Some d ->
                       drawing_draft_ref :=
                         Some { d with di_kind =
                                          Dk_arrow (!drawing_drag_start_nx,
                                                    !drawing_drag_start_ny,
                                                    clamp01 nx, clamp01 ny) };
                       throttle_render ()
                   | Some `Rect, Some d ->
                       let x0 = min !drawing_drag_start_nx (clamp01 nx) in
                       let y0 = min !drawing_drag_start_ny (clamp01 ny) in
                       let x1 = max !drawing_drag_start_nx (clamp01 nx) in
                       let y1 = max !drawing_drag_start_ny (clamp01 ny) in
                       drawing_draft_ref :=
                         Some { d with di_kind = Dk_rect (x0, y0, x1, y1) };
                       throttle_render ()
                   | _ -> ()
                 end else begin
                   let (ox0, oy0, ox1, oy1) = !drawing_drag_orig_bounds in
                   let min_size = 0.02 in
                   let (nx0, ny0, nx1, ny1) =
                     match !drawing_drag_mode_ref with
                     | Drawing_move ->
                         let dx = nx -. !drawing_drag_start_nx in
                         let dy = ny -. !drawing_drag_start_ny in
                         let dx = max (-.ox0) (min (1.0 -. ox1) dx) in
                         let dy = max (-.oy0) (min (1.0 -. oy1) dy) in
                         (ox0 +. dx, oy0 +. dy, ox1 +. dx, oy1 +. dy)
                     | Drawing_resize (hx, hy) ->
                         let x0 =
                           if hx < 0 then min (clamp01 nx) (ox1 -. min_size)
                           else ox0 in
                         let x1 =
                           if hx > 0 then max (clamp01 nx) (ox0 +. min_size)
                           else ox1 in
                         let y0 =
                           if hy < 0 then min (clamp01 ny) (oy1 -. min_size)
                           else oy0 in
                         let y1 =
                           if hy > 0 then max (clamp01 ny) (oy0 +. min_size)
                           else oy1 in
                         (x0, y0, x1, y1)
                   in
                   match !drawing_drag_info, !drawing_drag_orig_kind with
                   | Some info, Some orig_kind ->
                       let new_kind =
                         transform_drawing_kind orig_kind
                           ~orig_rect:!drawing_drag_orig_bounds
                           ~new_rect:(nx0, ny0, nx1, ny1)
                       in
                       drawing_draft_ref :=
                         Some { info with di_page = idx; di_kind = new_kind };
                       throttle_render ()
                   | _ -> ()
                 end
             | _ -> ()
           end else begin
             drawing_dragging := false;
             drawing_drag_id_ref := None;
             drawing_draft_ref := None;
             render_cur ()
           end
         end else if !region_dragging then begin
           if h_mouse_left_pressed () then begin
             match fixed_page_point_at_window_pos mx my with
             | Some (idx, nx, ny) when idx = !region_drag_page ->
                 let (ox0, oy0, ox1, oy1) = !region_drag_orig_rect in
                 let min_size = 0.01 in
                 let clamp v = max 0.0 (min 1.0 v) in
                 let (x0, y0, x1, y1) =
                   match !region_drag_mode_ref with
                   | Region_drag_new ->
                       (!region_drag_start_nx, !region_drag_start_ny, nx, ny)
                   | Region_drag_move ->
                       let dx = nx -. !region_drag_start_nx in
                       let dy = ny -. !region_drag_start_ny in
                       let dx = max (-.ox0) (min (1.0 -. ox1) dx) in
                       let dy = max (-.oy0) (min (1.0 -. oy1) dy) in
                       (ox0 +. dx, oy0 +. dy, ox1 +. dx, oy1 +. dy)
                   | Region_drag_resize (hx, hy) ->
                       let x0 =
                         if hx < 0 then min (clamp nx) (ox1 -. min_size)
                         else ox0 in
                       let x1 =
                         if hx > 0 then max (clamp nx) (ox0 +. min_size)
                         else ox1 in
                       let y0 =
                         if hy < 0 then min (clamp ny) (oy1 -. min_size)
                         else oy0 in
                       let y1 =
                         if hy > 0 then max (clamp ny) (oy0 +. min_size)
                         else oy1 in
                       (x0, y0, x1, y1)
                 in
                 let (cr, cg, cb) =
                   match !region_drag_existing with
                   | Some n -> note_region_rgb n
                   | None -> current_highlight_rgb ()
                 in
                 region_draft_ref := Some (idx, x0, y0, x1, y1, (cr, cg, cb));
                 throttle_render ()
             | _ -> ()
           end else begin
             region_dragging := false;
             region_drag_note_id_ref := None;
             region_draft_ref := None;
             render_cur ()
           end
         end else if !fixed_hand_dragging then begin
           if h_mouse_left_pressed () then begin
             let dx = float (mx - !fixed_hand_start_mx) in
             let dy = float (my - !fixed_hand_start_my) in
             if !fixed_continuous_ref && !pdf_mode_ref then begin
               fixed_pan_x_ref := !fixed_hand_start_pan_x +. dx;
               fixed_pan_y_ref := 0.0;
               fixed_clamp_pan ();
               let _, total_h = continuous_geometry () in
               let viewport_h = float (max 1 canvas.Engine.height) in
               let max_scroll = max 0.0 (total_h -. viewport_h) in
               continuous_scroll_ref :=
                 max 0.0 (min max_scroll (!fixed_hand_start_scroll -. dy));
               sync_continuous_current_page ()
             end else begin
               fixed_pan_x_ref := !fixed_hand_start_pan_x +. dx;
               fixed_pan_y_ref := !fixed_hand_start_pan_y +. dy;
               fixed_clamp_pan ()
             end;
             let now = Unix.gettimeofday () in
             if now -. !sel_last_render > 0.025 then begin
               sel_last_render := now;
               render_cur ()
             end
           end else
             fixed_hand_dragging := false
         end else if !sel_dragging && h_mouse_left_pressed () then
           match pos_to_anchor ev with
           | Some p ->
               sel_cursor := Some p;
               throttle_render ()
           | None -> ())
       Trigger.pointer_motion);
  Widget.add_connection reader_widget
    (Widget.connect_main reader_widget reader_widget
       (fun _ _ ev ->
         let kind = Trigger.event_kind ev in
         let right_up =
           kind = `Mouse_button_up
           && Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button = 3
         in
         if !drawing_dragging then begin
           drawing_dragging := false;
           select_mouse_down := false;
           let mx, my = Mouse.pointer_pos ev in
           let draft = !drawing_draft_ref in
           let was_new = !drawing_drag_is_new in
           let new_kind = !drawing_drag_new_kind in
           let drag_id = !drawing_drag_id_ref in
           let moved =
             abs (mx - !drawing_drag_start_mx) > 4
             || abs (my - !drawing_drag_start_my) > 4
           in
           drawing_draft_ref := None;
           drawing_drag_id_ref := None;
           drawing_drag_new_kind := None;
           drawing_drag_info := None;
           drawing_drag_orig_kind := None;
           if was_new then begin
             (match draft with
              | Some d ->
                  (match new_kind, d.di_kind with
                   | Some `Ink, Dk_ink pts when moved && List.length pts >= 2 ->
                       ignore
                         (create_drawing_annotation ~page_idx:d.di_page
                            ~kind:(Dk_ink (List.rev pts))
                            ~color:d.di_color ~width:d.di_width)
                   | Some `Arrow, Dk_arrow (x0, y0, x1, y1) when moved ->
                       let dx = x1 -. x0 and dy = y1 -. y0 in
                       if sqrt (dx *. dx +. dy *. dy) >= 0.015 then
                         ignore
                           (create_drawing_annotation ~page_idx:d.di_page
                              ~kind:(Dk_arrow (x0, y0, x1, y1))
                              ~color:d.di_color ~width:d.di_width)
                       else render_cur ()
                   | Some `Rect, Dk_rect (x0, y0, x1, y1) when moved ->
                       if x1 -. x0 >= 0.01 && y1 -. y0 >= 0.01 then
                         ignore
                           (create_drawing_annotation ~page_idx:d.di_page
                              ~kind:(Dk_rect (x0, y0, x1, y1))
                              ~color:d.di_color ~width:d.di_width)
                       else render_cur ()
                   | _ -> render_cur ())
              | None -> render_cur ())
           end else begin
             (match drag_id, draft with
              | Some id, Some d when moved ->
                  commit_drawing_geometry id d.di_kind
              | _ -> render_cur ())
           end
         end else if !stamp_pending_ref <> None
                    && kind = `Mouse_button_up
                    && Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button = 1
         then begin
           let pending = !stamp_pending_ref in
           stamp_pending_ref := None;
           (match pending with
            | Some (idx, nx, ny)
              when !fixed_mode_ref && !fixed_tool_ref = `Stamp ->
                show_stamp_picker_dialog ~page_idx:idx ~x:nx ~y:ny
            | _ -> ())
         end else if !region_dragging then begin
           region_dragging := false;
           select_mouse_down := false;
           let mx, my = Mouse.pointer_pos ev in
           let draft = !region_draft_ref in
           let existing = !region_drag_existing in
           let mode = !region_drag_mode_ref in
           let moved =
             abs (mx - !region_drag_start_mx) > 4
             || abs (my - !region_drag_start_my) > 4
           in
           region_draft_ref := None;
           region_drag_note_id_ref := None;
           match existing, mode, draft with
           | Some n, (Region_drag_move | Region_drag_resize _),
             Some (_, x0, y0, x1, y1, _) when moved ->
               let x0, y0, x1, y1 = normalize_region (x0, y0, x1, y1) in
               if x1 -. x0 >= 0.008 && y1 -. y0 >= 0.008 then
                 commit_region_geometry n.Db.n_id x0 y0 x1 y1
               else
                 render_cur ()
           | Some n, _, _ ->
               render_cur ();
               let color =
                 if String.trim n.Db.n_region_color <> "" then
                   n.Db.n_region_color
                 else current_highlight_color ()
               in
               show_region_action_dialog ~page_idx:n.Db.n_chapter_index
                 ~x0:n.Db.n_region_x0 ~y0:n.Db.n_region_y0
                 ~x1:n.Db.n_region_x1 ~y1:n.Db.n_region_y1
                 ~color ~existing:(Some n)
           | None, _, Some (idx, x0, y0, x1, y1, (cr, cg, cb)) when moved ->
               render_cur ();
               let x0, y0, x1, y1 = normalize_region (x0, y0, x1, y1) in
               if x1 -. x0 >= 0.01 && y1 -. y0 >= 0.01 then
                 show_region_action_dialog ~page_idx:idx ~x0 ~y0 ~x1 ~y1
                   ~color:(hex_of_rgb (cr, cg, cb)) ~existing:None
           | None, _, _ ->
               render_cur ()
         end else if right_up && !fixed_mode_ref && !fixed_tool_ref = `Region then begin
           select_mouse_down := false;
           let mx, my = Mouse.pointer_pos ev in
           (match fixed_page_point_at_window_pos mx my with
            | Some (idx, nx, ny) ->
                (match region_hit_test idx nx ny with
                 | Some (n, _) ->
                     let color =
                       if String.trim n.Db.n_region_color <> "" then
                         n.Db.n_region_color
                       else current_highlight_color ()
                     in
                     show_region_action_dialog ~page_idx:n.Db.n_chapter_index
                       ~x0:n.Db.n_region_x0 ~y0:n.Db.n_region_y0
                       ~x1:n.Db.n_region_x1 ~y1:n.Db.n_region_y1
                       ~color ~existing:(Some n)
                 | None -> ())
            | None -> ())
         end else if !fixed_hand_dragging then begin
           fixed_hand_dragging := false;
           select_mouse_down := false;
           let mx, my = Mouse.pointer_pos ev in
           let moved =
             abs (mx - !fixed_hand_start_mx) > 4
             || abs (my - !fixed_hand_start_my) > 4
           in
           fixed_clamp_pan ();
           let link_clicked =
             if (not moved) && !fixed_mode_ref && !pdf_mode_ref then
               activate_fixed_link_at mx my
             else false
           in
           if not link_clicked then render_cur ()
         end else if right_up then begin
           select_mouse_down := false;
           (* 右键松开时弹出菜单：图形标注优先；否则选区优先，支持右键下划线 *)
           let mx, my = Mouse.pointer_pos ev in
           let handled_drawing =
             if !fixed_mode_ref then
               match !fixed_tool_ref with
               | `Select | `Ink | `Arrow | `Rect | `Stamp ->
                   (match fixed_page_point_at_window_pos mx my with
                    | Some (idx, nx, ny) ->
                        (match drawing_hit_test idx nx ny with
                         | Some (d, _) ->
                             selected_drawing_id_ref := d.di_id;
                             render_cur ();
                             show_drawing_action_dialog d;
                             true
                         | None -> false)
                    | None -> false)
               | _ -> false
             else false
           in
           if not handled_drawing then begin
             let range =
               match h_selection_range () with
               | Some r -> Some r
               | None ->
                   let from_pos =
                     match underline_at_pos mx my with
                     | Some target -> target_range target
                     | None -> None
                   in
                   match from_pos with
                   | Some _ as r -> r
                   | None -> !context_range_ref
             in
             match range with
             | Some r -> show_selection_menu mx my r
             | None -> ()
           end
         end else begin
           let was_sel = !sel_dragging in
           let down_here = !select_mouse_down in
           select_mouse_down := false;
           if was_sel then begin
             sel_dragging := false;
             (match h_selection_range () with
              | Some (ch, s, e) ->
                  let text = h_selected_text ch s e in
                  (match !kernel_ref with
                   | Some k -> Kernel.select_text k text s e
                   | None -> ());
                  Gui_plugin_registry.dispatch_selection
                    Gui_plugin_registry.default text (Some (s, e))
              | None ->
                  (match !kernel_ref with
                   | Some k -> Kernel.clear_selection k
                   | None -> ());
                  Gui_plugin_registry.dispatch_selection
                    Gui_plugin_registry.default "" None)
           end;
           if down_here && !fixed_mode_ref && !pdf_mode_ref then begin
             let mx, my = Mouse.pointer_pos ev in
             let moved =
               abs (mx - !select_start_mx) > 4
               || abs (my - !select_start_my) > 4
             in
             if (not moved)
                && ((not !select_created_selection)
                    || h_selection_range () = None) then begin
               if activate_fixed_link_at mx my then h_reset_selection ()
             end
           end;
           if was_sel || down_here then begin
             render_marks_only ();
             !refresh_notes_ref ()
           end
         end)
       Trigger.buttons_up);
  (* 鼠标滚轮：文本模式翻页；PDF 模式优先滚动页面，到边界再翻页；
     Ctrl + 滚轮缩放 PDF 页面 *)
  Widget.add_connection reader_widget
    (Widget.connect_main reader_widget reader_widget
       (fun _ _ ev ->
         if Trigger.event_kind ev = `Mouse_wheel then begin
           let wy = Mouse.wheel_y ev in
           let now = Unix.gettimeofday () in
           if wy <> 0 then begin
             if !fixed_mode_ref then begin
               let ctrl =
                 Tsdl.Sdl.get_mod_state () land Tsdl.Sdl.Kmod.ctrl <> 0
               in
               if ctrl then begin
                 if now -. !last_wheel_turn >= 0.08 then begin
                   last_wheel_turn := now;
                   pdf_view_action (if wy < 0 then "zoom_out" else "zoom_in")
                 end
               end else if now -. !last_wheel_turn >= 0.05 then begin
                 last_wheel_turn := now;
                 let down = wy < 0 in
                 if !fixed_continuous_ref && !pdf_mode_ref then
                   ignore (fixed_scroll_wheel ~down)
                 else if not (fixed_scroll_wheel ~down) then
                   go_page (if down then 1 else -1)
               end
             end else if now -. !last_wheel_turn >= 0.2 then begin
               last_wheel_turn := now;
               go_page (if wy < 0 then 1 else -1)
             end
           end
         end)
       [Tsdl.Sdl.Event.mouse_wheel]);
  (* 右侧笔记分隔线也做成可拖动的手柄，用来调整笔记栏宽度 *)
