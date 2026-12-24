(** 阅读区交互状态与拖拽启动辅助（手形平移、选区、区域框选、图形标注、图章）。 *)

open Runtime_state
open Drawing_annotations
open Reader_geometry
open Fixed_page_render

type host = {
  h_reset_selection : unit -> unit;
}
let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () = match !host_ref with Some h -> h | None -> failwith "reader interaction host not initialized"
let h_reset_selection () = (get_host ()).h_reset_selection ()

let fixed_hand_dragging = ref false
let fixed_hand_start_mx = ref 0
let fixed_hand_start_my = ref 0
let fixed_hand_start_pan_x = ref 0.0
let fixed_hand_start_pan_y = ref 0.0
let fixed_hand_start_scroll = ref 0.0
(* 区域框选拖拽状态 *)
let region_dragging = ref false
let region_drag_page = ref (-1)
let region_drag_start_mx = ref 0
let region_drag_start_my = ref 0
let region_drag_start_nx = ref 0.0
let region_drag_start_ny = ref 0.0
let region_drag_existing : Db.note option ref = ref None
let region_drag_mode_ref = ref Region_drag_new
let region_drag_orig_rect = ref (0.0, 0.0, 0.0, 0.0)
let select_mouse_down = ref false
let select_created_selection = ref false
let select_start_mx = ref 0
let select_start_my = ref 0
(* 图形标注拖拽状态 *)
let drawing_dragging = ref false
let drawing_drag_page = ref (-1)
let drawing_drag_mode_ref = ref Drawing_move
let drawing_drag_start_mx = ref 0
let drawing_drag_start_my = ref 0
let drawing_drag_start_nx = ref 0.0
let drawing_drag_start_ny = ref 0.0
let drawing_drag_is_new = ref false
let drawing_drag_new_kind : [ `Ink | `Arrow | `Rect ] option ref = ref None
let drawing_drag_orig_kind : drawing_kind option ref = ref None
let drawing_drag_orig_bounds = ref (0.0, 0.0, 0.0, 0.0)
let drawing_drag_info : drawing_info option ref = ref None
let stamp_pending_ref : (int * float * float) option ref = ref None
let start_text_selection ev mx my =
  select_mouse_down := true;
  select_created_selection := false;
  select_start_mx := mx;
  select_start_my := my;
  let now = Unix.gettimeofday () in
  let is_double_click =
    match !last_reader_click with
    | Some (lx, ly, t) ->
        now -. t < 0.5
        && abs (mx - lx) <= 6 && abs (my - ly) <= 6
    | None -> false
  in
  last_reader_click := Some (mx, my, now);
  let start_selection () =
    match pos_to_anchor ev with
    | Some p ->
        select_created_selection := true;
        context_range_ref := None;
        sel_anchor := Some p;
        sel_cursor := Some p;
        sel_dragging := true;
        sel_last_render := 0.0;
        render_marks_only ()
    | None -> ()
  in
  (* 只有双击下划线才定位/跳转；单击下划线保持普通划词选择 *)
  if is_double_click then
    match underline_at_pos mx my with
    | Some target ->
        select_mouse_down := false;
        handle_underline_click target ~force_double:true
    | None -> start_selection ()
  else start_selection ()
let start_existing_drawing_drag (d : drawing_info) mode idx nx ny mx my =
  select_mouse_down := false;
  sel_dragging := false;
  region_dragging := false;
  drawing_dragging := true;
  drawing_drag_page := idx;
  drawing_drag_start_mx := mx;
  drawing_drag_start_my := my;
  drawing_drag_start_nx := nx;
  drawing_drag_start_ny := ny;
  drawing_drag_mode_ref := mode;
  drawing_drag_is_new := false;
  drawing_drag_new_kind := None;
  drawing_drag_info := Some d;
  drawing_drag_orig_kind := Some d.di_kind;
  drawing_drag_orig_bounds := drawing_bounds d.di_kind;
  drawing_drag_id_ref := d.di_id;
  selected_drawing_id_ref := d.di_id;
  drawing_draft_ref := Some { d with di_page = idx };
  render_cur ()
let start_new_drawing_drag kind idx nx ny mx my =
  h_reset_selection ();
  select_mouse_down := false;
  sel_dragging := false;
  region_dragging := false;
  drawing_dragging := true;
  drawing_drag_page := idx;
  drawing_drag_start_mx := mx;
  drawing_drag_start_my := my;
  drawing_drag_start_nx := nx;
  drawing_drag_start_ny := ny;
  drawing_drag_is_new := true;
  drawing_drag_new_kind := Some kind;
  drawing_drag_info := None;
  drawing_drag_orig_kind := None;
  drawing_drag_id_ref := None;
  selected_drawing_id_ref := None;
  let (dk, w) =
    match kind with
    | `Ink -> (Dk_ink [ (nx, ny) ], default_ink_width)
    | `Arrow -> (Dk_arrow (nx, ny, nx, ny), default_shape_width)
    | `Rect -> (Dk_rect (nx, ny, nx, ny), default_shape_width)
  in
  drawing_draft_ref :=
    Some { di_id = None; di_page = idx; di_kind = dk;
           di_color = default_drawing_color; di_width = w };
  render_cur ()
