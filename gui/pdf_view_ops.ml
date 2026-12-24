(** PDF 固定版式视图操作：缩放、旋转、适合页面/宽度、连续滚动/双页切换、滚轮与视图状态持久化。 *)

open Runtime_state
open Fixed_layout
open Drawing_annotations

type host = {
  h_do_refresh_toolbar : unit -> unit;
  h_refresh_page_highlights : unit -> unit;
  h_refresh_page_notes : unit -> unit;
  h_refresh_statusbar : unit -> unit;
  h_render_cur : unit -> unit;
  h_reset_selection : unit -> unit;
  h_save_current_anchor : unit -> unit;
  h_thumbnails_page_changed : unit -> unit;
  h_update_reader_cursor : unit -> unit;
  h_clear_region_draft : unit -> unit;
}

let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () = match !host_ref with Some h -> h | None -> failwith "pdf view host not initialized"
let h_do_refresh_toolbar () = (get_host ()).h_do_refresh_toolbar ()
let h_refresh_page_highlights () = (get_host ()).h_refresh_page_highlights ()
let h_refresh_page_notes () = (get_host ()).h_refresh_page_notes ()
let h_refresh_statusbar () = (get_host ()).h_refresh_statusbar ()
let h_render_cur () = (get_host ()).h_render_cur ()
let h_reset_selection () = (get_host ()).h_reset_selection ()
let h_save_current_anchor () = (get_host ()).h_save_current_anchor ()
let h_thumbnails_page_changed () = (get_host ()).h_thumbnails_page_changed ()
let h_update_reader_cursor () = (get_host ()).h_update_reader_cursor ()
let h_clear_region_draft () = (get_host ()).h_clear_region_draft ()

let refresh_pdf_toolbar () =
  try h_do_refresh_toolbar () with _ -> ()

let fixed_current_relative_zoom () =
  if !fixed_spread_ref && !pdf_mode_ref then begin
    match spread_metrics () with
    | Some m when m.sm_base_scale > 0.0 ->
        (match !fixed_fit_ref with
         | Engine.Fit_zoom z -> z
         | _ -> m.sm_scale /. m.sm_base_scale)
    | _ ->
        (match !fixed_fit_ref with
         | Engine.Fit_zoom z -> z
         | _ -> !fixed_zoom_ref)
  end else if !fixed_continuous_ref && !pdf_mode_ref then begin
    match !engine_canvas with
    | None -> !fixed_zoom_ref
    | Some canvas ->
        let sizes = ensure_fixed_page_sizes () in
        if Array.length sizes = 0 then !fixed_zoom_ref
        else begin
          let idx =
            if !engine_cur_page >= 0
               && !engine_cur_page < Array.length sizes then !engine_cur_page
            else 0
          in
          let w_pt, h_pt = sizes.(idx) in
          let rot = ((!fixed_rotation_ref mod 360) + 360) mod 360 in
          let rotated = rot = 90 || rot = 270 in
          let rw, rh =
            if rotated then (max 1.0 h_pt, max 1.0 w_pt)
            else (max 1.0 w_pt, max 1.0 h_pt)
          in
          let cw = float (max 1 canvas.Engine.width) in
          let ch = float (max 1 canvas.Engine.height) in
          let base = min (cw /. rw) (ch /. rh) in
          let scale =
            match !fixed_fit_ref with
            | Engine.Fit_page -> base
            | Engine.Fit_width -> cw /. rw
            | Engine.Fit_actual -> 1.0
            | Engine.Fit_zoom z -> base *. z
          in
          if base > 0.0 then scale /. base else !fixed_zoom_ref
        end
  end else
  match !fixed_view_rect_ref with
  | Some r when r.Engine.fx_base_scale > 0.0 ->
      r.Engine.fx_scale /. r.Engine.fx_base_scale
  | _ ->
      (match !fixed_fit_ref with
       | Engine.Fit_zoom z -> z
       | _ -> !fixed_zoom_ref)

let continuous_page_at_scroll (geoms : continuous_page_geom array)
    (scroll : float) (viewport_h : float) : int =
  let n = Array.length geoms in
  if n = 0 then 0
  else begin
    let ref_y = scroll +. viewport_h *. 0.25 in
    let cur = ref 0 in
    (try
       for i = 0 to n - 1 do
         let g = geoms.(i) in
         if ref_y >= g.cg_top then begin
           if ref_y < g.cg_top +. g.cg_h then begin
             cur := i;
             raise Exit
           end else
             cur := i
         end
       done
     with Exit -> ());
    !cur
  end

let sync_continuous_current_page () =
  if !fixed_continuous_ref && !pdf_mode_ref then begin
    let geoms, _ = continuous_geometry () in
    if Array.length geoms > 0 then begin
      let viewport_h =
        match !engine_canvas with
        | Some c -> float (max 1 c.Engine.height)
        | None -> 1.0
      in
      let idx = continuous_page_at_scroll geoms !continuous_scroll_ref viewport_h in
      if idx <> !engine_cur_page then begin
        engine_cur_page := idx;
        h_refresh_page_highlights ();
        h_refresh_page_notes ();
        h_refresh_statusbar ();
        (try h_thumbnails_page_changed () with _ -> ());
        h_save_current_anchor ();
        (match !db_ref, !kernel_ref with
         | Some d, Some k ->
             (match (Kernel.get_ctx k).Plugin_intf.current_book with
              | Some b ->
                  (try
                     Db.save_setting d ("page_" ^ b.Plugin_intf.id)
                       (string_of_int idx)
                   with _ -> ())
              | None -> ())
         | _ -> ());
        (match !kernel_ref with
         | Some k -> (try Kernel.go_to_page k (idx + 1) with _ -> ())
         | None -> ());
        Gui_plugin_registry.dispatch_page_change Gui_plugin_registry.default
          (idx + 1);
        (try !refresh_notes_ref () with _ -> ())
      end
    end
  end

(* 滚轮滚动固定页；返回 true 表示页面发生滚动，false 表示已到边界/无需滚动 *)
let fixed_scroll_wheel ~(down : bool) : bool =
  if !fixed_continuous_ref && !pdf_mode_ref then begin
    let _, total_h = continuous_geometry () in
    let viewport_h =
      match !engine_canvas with
      | Some c -> float (max 1 c.Engine.height)
      | None -> 1.0
    in
    let max_scroll = max 0.0 (total_h -. viewport_h) in
    let before = !continuous_scroll_ref in
    let step = 72.0 in
    let dir = if down then 1.0 else -1.0 in
    let next = max 0.0 (min max_scroll (before +. dir *. step)) in
    if abs_float (next -. before) > 0.1 then begin
      continuous_scroll_ref := next;
      sync_continuous_current_page ();
      h_render_cur ();
      true
    end else
      false
  end else if !fixed_spread_ref && !pdf_mode_ref then begin
    fixed_clamp_pan ();
    match !engine_canvas with
    | None -> false
    | Some _ ->
        let before_y = !fixed_pan_y_ref in
        let step = 64.0 in
        let dir = if down then -1.0 else 1.0 in
        fixed_pan_y_ref := before_y +. dir *. step;
        fixed_clamp_pan ();
        if abs_float (!fixed_pan_y_ref -. before_y) > 0.01 then begin
          h_render_cur ();
          true
        end else begin
          fixed_pan_y_ref := before_y;
          false
        end
  end else begin
    fixed_clamp_pan ();
    match !engine_canvas, !fixed_view_rect_ref with
    | Some _, Some _ ->
        let before_y = !fixed_pan_y_ref in
        let step = 64.0 in
        let dir = if down then -1.0 else 1.0 in
        fixed_pan_y_ref := before_y +. dir *. step;
        fixed_clamp_pan ();
        if abs_float (!fixed_pan_y_ref -. before_y) > 0.01 then begin
          h_render_cur ();
          true
        end else begin
          fixed_pan_y_ref := before_y;
          false
        end
    | _ -> false
  end

let set_fixed_fit (fit : Engine.page_fit) =
  fixed_fit_ref := fit;
  (match fit with
   | Engine.Fit_page | Engine.Fit_width | Engine.Fit_actual ->
       fixed_zoom_ref := 1.0
   | Engine.Fit_zoom z -> fixed_zoom_ref := z);
  fixed_reset_pan ();
  if !fixed_continuous_ref && !pdf_mode_ref then
    continuous_scroll_pending_ref := Some !engine_cur_page;
  h_render_cur ();
  refresh_pdf_toolbar ()

let save_pdf_view_state () =
  if !fixed_mode_ref && !pdf_mode_ref then
    match !db_ref, !kernel_ref with
    | Some db, Some k ->
        (match (Kernel.get_ctx k).Plugin_intf.current_book with
         | Some book ->
             let fit_name =
               match !fixed_fit_ref with
               | Engine.Fit_page -> "fit_page"
               | Engine.Fit_width -> "fit_width"
               | Engine.Fit_actual -> "actual"
               | Engine.Fit_zoom _ -> "zoom"
             in
             let tool =
               match !fixed_tool_ref with
               | `Hand -> "hand"
               | `Region -> "region"
               | `Ink -> "ink"
               | `Arrow -> "arrow"
               | `Rect -> "rect"
               | `Stamp -> "stamp"
               | `Select -> "select"
             in
             let json =
               Yojson.Basic.to_string
                 (`Assoc [
                     ("fit", `String fit_name);
                     ("zoom", `Float !fixed_zoom_ref);
                     ("rotation", `Int !fixed_rotation_ref);
                     ("tool", `String tool);
                     ("continuous", `Bool !fixed_continuous_ref);
                     ("spread", `Bool !fixed_spread_ref);
                   ])
             in
             (try
                Db.save_setting db ("pdf_view_" ^ book.Plugin_intf.id) json
              with _ -> ())
         | None -> ())
    | _ -> ()

let pdf_view_action (action : string) : unit =
  if !fixed_mode_ref then begin
    let choose_tool tool =
      fixed_tool_ref := tool;
      h_clear_region_draft ();
      drawing_draft_ref := None;
      drawing_drag_id_ref := None;
      selected_drawing_id_ref := None;
      h_reset_selection ();
      h_update_reader_cursor ();
      h_render_cur ();
      refresh_pdf_toolbar ()
    in
    (match action with
    | "select" -> choose_tool `Select
    | "hand" -> choose_tool `Hand
    | "region" -> choose_tool `Region
    | "ink" -> choose_tool `Ink
    | "arrow" -> choose_tool `Arrow
    | "rect" -> choose_tool `Rect
    | "stamp" -> choose_tool `Stamp
    | "toggle_region" ->
        choose_tool (if !fixed_tool_ref = `Region then `Select else `Region)
    | "toggle_ink" ->
        choose_tool (if !fixed_tool_ref = `Ink then `Select else `Ink)
    | "toggle_arrow" ->
        choose_tool (if !fixed_tool_ref = `Arrow then `Select else `Arrow)
    | "toggle_rect" ->
        choose_tool (if !fixed_tool_ref = `Rect then `Select else `Rect)
    | "toggle_stamp" ->
        choose_tool (if !fixed_tool_ref = `Stamp then `Select else `Stamp)
    | "zoom_in" ->
        let z = fixed_current_relative_zoom () *. 1.25 in
        set_fixed_fit (Engine.Fit_zoom (max 0.25 (min 8.0 z)))
    | "zoom_out" ->
        let z = fixed_current_relative_zoom () /. 1.25 in
        set_fixed_fit (Engine.Fit_zoom (max 0.25 (min 8.0 z)))
    | "rotate" ->
        fixed_rotation_ref := (!fixed_rotation_ref + 90) mod 360;
        fixed_reset_pan ();
        if !fixed_continuous_ref then
          continuous_scroll_pending_ref := Some !engine_cur_page;
        h_render_cur ();
        refresh_pdf_toolbar ()
    | "fit_page" -> set_fixed_fit Engine.Fit_page
    | "fit_width" -> set_fixed_fit Engine.Fit_width
    | "toggle_continuous" ->
        if !pdf_mode_ref then begin
        fixed_continuous_ref := not !fixed_continuous_ref;
        fixed_spread_ref := false;
        fixed_spread_geom_ref := [||];
        if !fixed_continuous_ref then begin
          (match !fixed_fit_ref with
           | Engine.Fit_page ->
               fixed_fit_ref := Engine.Fit_width;
               fixed_zoom_ref := 1.0
           | _ -> ());
          fixed_reset_pan ();
          fixed_view_rect_ref := None;
          continuous_last_canvas_ref := None;
          continuous_scroll_ref := 0.0;
          continuous_scroll_pending_ref := Some !engine_cur_page
        end else begin
          fixed_reset_pan ();
          continuous_last_canvas_ref := None;
          continuous_scroll_pending_ref := None;
          fixed_continuous_geom_ref := [||];
          fixed_view_rect_ref := None
        end;
        h_render_cur ();
        h_refresh_statusbar ();
        refresh_pdf_toolbar ()
        end
    | "toggle_spread" ->
        if !pdf_mode_ref then begin
        fixed_spread_ref := not !fixed_spread_ref;
        if !fixed_spread_ref then begin
          fixed_continuous_ref := false;
          continuous_last_canvas_ref := None;
          continuous_scroll_pending_ref := None;
          fixed_continuous_geom_ref := [||];
          fixed_view_rect_ref := None;
          fixed_spread_geom_ref := [||];
          fixed_reset_pan ()
        end else begin
          fixed_spread_geom_ref := [||];
          fixed_view_rect_ref := None;
          fixed_reset_pan ()
        end;
        h_render_cur ();
        h_refresh_statusbar ();
        refresh_pdf_toolbar ()
        end
    | _ -> ());
    save_pdf_view_state ()
  end

let () =
  Menubar.pdf_mode_get := (fun () -> !fixed_mode_ref);
  Menubar.pdf_page_modes_get := (fun () -> !pdf_mode_ref);
  Menubar.pdf_tool_get := (fun () ->
    match !fixed_tool_ref with
    | `Hand -> "hand"
    | `Region -> "region"
    | `Ink -> "ink"
    | `Arrow -> "arrow"
    | `Rect -> "rect"
    | `Stamp -> "stamp"
    | `Select -> "select");
  Menubar.pdf_fit_get := (fun () ->
    match !fixed_fit_ref with
    | Engine.Fit_page -> "fit_page"
    | Engine.Fit_width -> "fit_width"
    | Engine.Fit_zoom _ -> "zoom"
    | Engine.Fit_actual -> "actual");
  Menubar.pdf_continuous_get := (fun () -> !fixed_continuous_ref);
  Menubar.pdf_spread_get := (fun () -> !fixed_spread_ref);
  Menubar.pdf_action_cb := pdf_view_action

(** TOC 布局引用 *)
