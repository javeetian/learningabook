(** 固定版式图形标注：类型/状态、JSON 解析持久化数据、几何变换、命中测试与 Engine 叠加层转换。 *)

open Ui_colors

(* ── 固定版式图形标注：手写笔迹 / 箭头 / 矩形 / 图章 ── *)
type drawing_kind =
  | Dk_ink of (float * float) list
  | Dk_arrow of float * float * float * float
  | Dk_rect of float * float * float * float
  | Dk_stamp of float * float * string * float
type drawing_info = {
  di_id : int option;
  di_page : int;              (* 0-based 页索引 *)
  di_kind : drawing_kind;
  di_color : int * int * int;
  di_width : float;           (* 页面短边归一化线宽 *)
}
type drawing_drag_mode =
  | Drawing_move
  | Drawing_resize of int * int
let all_annotations_ref : Db.annotation list ref = ref []
(* 草稿：新建笔迹/形状或拖动移动/缩放中的实时预览 *)
let drawing_draft_ref : drawing_info option ref = ref None
(* 正在拖动的已有标注 id：隐藏原位置，仅显示草稿 *)
let drawing_drag_id_ref : int option ref = ref None
(* 当前选中的图形标注（显示四角缩放手柄） *)
let selected_drawing_id_ref : int option ref = ref None
let default_drawing_color = (229, 57, 53)
let default_drawing_color_hex = "#E53935"
let default_ink_width = 0.004
let default_shape_width = 0.0035
let stamp_default_size = 0.075

(* ── 图形标注几何解析、变换、命中测试与叠加层 ── *)

let json_number (j : Yojson.Basic.t) : float option =
  match j with
  | `Float f -> Some f
  | `Int n -> Some (float_of_int n)
  | _ -> None

let drawing_kind_of_annotation (a : Db.annotation) : drawing_kind option =
  try
    let json = Yojson.Basic.from_string a.Db.an_data in
    match a.Db.an_kind, json with
    | "ink", `Assoc fields ->
        (match List.assoc_opt "points" fields with
         | Some (`List pts) ->
             let points =
               List.filter_map (function
                 | `List [ x; y ] ->
                     (match json_number x, json_number y with
                      | Some fx, Some fy -> Some (fx, fy)
                      | _ -> None)
                 | _ -> None) pts
             in
             if points = [] then None else Some (Dk_ink points)
         | _ -> None)
    | ("arrow" | "rect"), `Assoc fields ->
        let num k =
          match List.assoc_opt k fields with
          | Some v -> json_number v
          | None -> None
        in
        (match num "x0", num "y0", num "x1", num "y1" with
         | Some x0, Some y0, Some x1, Some y1 ->
             if a.Db.an_kind = "arrow" then Some (Dk_arrow (x0, y0, x1, y1))
             else Some (Dk_rect (x0, y0, x1, y1))
         | _ -> None)
    | "stamp", `Assoc fields ->
        let num k =
          match List.assoc_opt k fields with
          | Some v -> json_number v
          | None -> None
        in
        (match num "x", num "y", List.assoc_opt "text" fields with
         | Some x, Some y, Some (`String text) ->
             let size =
               match num "size" with
               | Some sz when sz > 0.0 -> sz
               | _ -> stamp_default_size
             in
             Some (Dk_stamp (x, y, text, size))
         | _ -> None)
    | _ -> None
  with _ -> None

let drawing_kind_to_data (kind : drawing_kind) : string =
  match kind with
  | Dk_ink points ->
      Yojson.Basic.to_string
        (`Assoc [
           ("points",
            `List (List.map (fun (x, y) -> `List [ `Float x; `Float y ])
                     points)) ])
  | Dk_arrow (x0, y0, x1, y1) | Dk_rect (x0, y0, x1, y1) ->
      Yojson.Basic.to_string
        (`Assoc [
           ("x0", `Float x0); ("y0", `Float y0);
           ("x1", `Float x1); ("y1", `Float y1) ])
  | Dk_stamp (x, y, text, size) ->
      Yojson.Basic.to_string
        (`Assoc [
           ("x", `Float x); ("y", `Float y);
           ("text", `String text); ("size", `Float size) ])

let drawing_kind_name (kind : drawing_kind) : string =
  match kind with
  | Dk_ink _ -> "ink"
  | Dk_arrow _ -> "arrow"
  | Dk_rect _ -> "rect"
  | Dk_stamp _ -> "stamp"

let drawing_of_annotation (a : Db.annotation) : drawing_info option =
  match drawing_kind_of_annotation a with
  | None -> None
  | Some kind ->
      let color =
        match parse_hex_color a.Db.an_color with
        | Some rgb -> rgb
        | None -> default_drawing_color
      in
      let width =
        if a.Db.an_width > 0.0005 then a.Db.an_width
        else if a.Db.an_kind = "ink" then default_ink_width
        else default_shape_width
      in
      Some { di_id = Some a.Db.an_id; di_page = a.Db.an_page_index;
             di_kind = kind; di_color = color; di_width = width }

let utf8_char_count (s : string) : int =
  let n = String.length s in
  let i = ref 0 and c = ref 0 in
  while !i < n do
    let dec = String.get_utf_8_uchar s !i in
    i := !i + max 1 (Uchar.utf_decode_length dec);
    incr c
  done;
  !c

(** 图形标注在未旋转页面归一化坐标中的包围盒 *)
let drawing_bounds (kind : drawing_kind) : float * float * float * float =
  match kind with
  | Dk_ink points ->
      (match points with
       | [] -> (0.0, 0.0, 0.0, 0.0)
       | (x, y) :: rest ->
           List.fold_left (fun (x0, y0, x1, y1) (px, py) ->
               (min x0 px, min y0 py, max x1 px, max y1 py))
             (x, y, x, y) rest)
  | Dk_arrow (x0, y0, x1, y1) | Dk_rect (x0, y0, x1, y1) ->
      (min x0 x1, min y0 y1, max x0 x1, max y0 y1)
  | Dk_stamp (cx, cy, text, size) ->
      let chars = max 1 (utf8_char_count text) in
      let hw = max (size *. 0.6) (0.31 *. float chars *. size) in
      let hh = max (size *. 0.65) (size *. 0.625 +. 0.01) in
      (max 0.0 (cx -. hw), max 0.0 (cy -. hh),
       min 1.0 (cx +. hw), min 1.0 (cy +. hh))

let clamp01 v = max 0.0 (min 1.0 v)

(** 将原始图形从 orig_rect 线性变换到 new_rect 内 *)
let transform_drawing_kind (kind : drawing_kind)
    ~(orig_rect : float * float * float * float)
    ~(new_rect : float * float * float * float) : drawing_kind =
  let (ox0, oy0, ox1, oy1) = orig_rect in
  let (nx0, ny0, nx1, ny1) = new_rect in
  let ow = max 0.0005 (ox1 -. ox0) and oh = max 0.0005 (oy1 -. oy0) in
  let sx = (nx1 -. nx0) /. ow and sy = (ny1 -. ny0) /. oh in
  let map (x, y) =
    (clamp01 (nx0 +. (x -. ox0) *. sx),
     clamp01 (ny0 +. (y -. oy0) *. sy))
  in
  match kind with
  | Dk_ink points -> Dk_ink (List.map map points)
  | Dk_arrow (x0, y0, x1, y1) ->
      let a, b = map (x0, y0) in
      let c, d = map (x1, y1) in
      Dk_arrow (a, b, c, d)
  | Dk_rect (x0, y0, x1, y1) ->
      let a, b = map (x0, y0) in
      let c, d = map (x1, y1) in
      Dk_rect (min a c, min b d, max a c, max b d)
  | Dk_stamp (cx, cy, text, size) ->
      let ncx, ncy = map (cx, cy) in
      let scale = (sx +. sy) /. 2.0 in
      Dk_stamp (ncx, ncy, text, max 0.025 (min 0.45 (size *. scale)))

let drawing_to_engine (d : drawing_info) ~(alpha : int) : Engine.fixed_drawing =
  let (r, g, b) = d.di_color in
  let kind =
    match d.di_kind with
    | Dk_ink pts -> Engine.Fd_ink pts
    | Dk_arrow (x0, y0, x1, y1) -> Engine.Fd_arrow (x0, y0, x1, y1)
    | Dk_rect (x0, y0, x1, y1) -> Engine.Fd_rect (x0, y0, x1, y1)
    | Dk_stamp (cx, cy, text, size) ->
        Engine.Fd_stamp (cx, cy, text, size)
  in
  { Engine.fd_kind = kind; fd_color = (r, g, b, alpha);
    fd_width = d.di_width }

(** 某页需要绘制的已保存图形标注 + 当前草稿 *)
let drawing_overlays_for_page (page_idx : int) : Engine.fixed_drawing list =
  let saved =
    List.filter_map (fun (a : Db.annotation) ->
        if a.Db.an_page_index <> page_idx then None
        else if !drawing_drag_id_ref = Some a.Db.an_id then None
        else
          match drawing_of_annotation a with
          | Some d -> Some (drawing_to_engine d ~alpha:230)
          | None -> None
      ) !all_annotations_ref
  in
  let draft =
    match !drawing_draft_ref with
    | Some d when d.di_page = page_idx ->
        [ drawing_to_engine d ~alpha:235 ]
    | _ -> []
  in
  saved @ draft

(** 选中图形的四角缩放手柄 *)
let drawing_handles_overlays_for_page (page_idx : int) : Engine.fixed_overlay list =
  match !selected_drawing_id_ref with
  | None -> []
  | Some id ->
      if !drawing_drag_id_ref = Some id then []
      else
        (match List.find_map (fun (a : Db.annotation) ->
            if a.Db.an_id <> id || a.Db.an_page_index <> page_idx then None
            else
              match drawing_of_annotation a with
              | None -> None
              | Some d ->
                  let (x0, y0, x1, y1) = drawing_bounds d.di_kind in
                  let (r, g, b) = d.di_color in
                  let hs = 0.012 in
                  Some (List.map (fun (cx, cy) ->
                      { Engine.fo_x0 = cx -. hs; fo_y0 = cy -. hs;
                        fo_x1 = cx +. hs; fo_y1 = cy +. hs;
                        fo_color = (r, g, b, 240);
                        fo_style = Engine.Fo_fill })
                      [ (x0, y0); (x1, y0); (x0, y1); (x1, y1) ])
          ) !all_annotations_ref with
         | Some handles -> handles
         | None -> [])

let drawing_point_to_segment_dist (px, py) (x0, y0) (x1, y1) : float =
  let vx = x1 -. x0 and vy = y1 -. y0 in
  let l2 = vx *. vx +. vy *. vy in
  if l2 < 1e-12 then sqrt ((px -. x0) ** 2.0 +. (py -. y0) ** 2.0)
  else begin
    let t = clamp01 (((px -. x0) *. vx +. (py -. y0) *. vy) /. l2) in
    let cx = x0 +. t *. vx and cy = y0 +. t *. vy in
    sqrt ((px -. cx) ** 2.0 +. (py -. cy) ** 2.0)
  end

let drawing_ink_hit (points : (float * float) list) (nx : float) (ny : float)
    ~(tol : float) : bool =
  match points with
  | [] -> false
  | [ (x, y) ] ->
      let dx = nx -. x and dy = ny -. y in
      sqrt (dx *. dx +. dy *. dy) <= tol *. 2.0
  | first :: rest ->
      let rec loop prev = function
        | [] -> false
        | cur :: tl ->
            if drawing_point_to_segment_dist (nx, ny) prev cur <= tol then true
            else loop cur tl
      in
      loop first rest

let drawing_hit_test (page_idx : int) (nx : float) (ny : float)
    : (drawing_info * drawing_drag_mode) option =
  let tol = 0.022 in
  let handle_tol = 0.02 in
  let selected_hit =
    match !selected_drawing_id_ref with
    | None -> None
    | Some id ->
        List.find_map (fun (a : Db.annotation) ->
            if a.Db.an_id <> id || a.Db.an_page_index <> page_idx then None
            else
              match drawing_of_annotation a with
              | None -> None
              | Some d ->
                  let (x0, y0, x1, y1) = drawing_bounds d.di_kind in
                  let dl = Float.abs (nx -. x0) and dr = Float.abs (nx -. x1) in
                  let dt = Float.abs (ny -. y0) and db = Float.abs (ny -. y1) in
                  let hx = if min dl dr <= handle_tol then
                      (if dl <= dr then -1 else 1) else 0 in
                  let hy = if min dt db <= handle_tol then
                      (if dt <= db then -1 else 1) else 0 in
                  if hx <> 0 && hy <> 0 then
                    Some (d, Drawing_resize (hx, hy))
                  else if nx >= x0 -. tol && nx <= x1 +. tol
                       && ny >= y0 -. tol && ny <= y1 +. tol then
                    Some (d, Drawing_move)
                  else None) !all_annotations_ref
  in
  match selected_hit with
  | Some _ as hit -> hit
  | None ->
      List.find_map (fun (a : Db.annotation) ->
          if a.Db.an_page_index <> page_idx then None
          else
            match drawing_of_annotation a with
            | None -> None
            | Some d ->
                let hit =
                  match d.di_kind with
                  | Dk_ink pts -> drawing_ink_hit pts nx ny ~tol
                  | Dk_arrow (x0, y0, x1, y1) ->
                      drawing_point_to_segment_dist (nx, ny) (x0, y0) (x1, y1)
                      <= tol
                  | Dk_rect (x0, y0, x1, y1) ->
                      let bx0 = min x0 x1 -. tol and bx1 = max x0 x1 +. tol in
                      let by0 = min y0 y1 -. tol and by1 = max y0 y1 +. tol in
                      nx >= bx0 && nx <= bx1 && ny >= by0 && ny <= by1
                  | Dk_stamp _ ->
                      let (x0, y0, x1, y1) = drawing_bounds d.di_kind in
                      nx >= x0 -. tol && nx <= x1 +. tol
                      && ny >= y0 -. tol && ny <= y1 +. tol
                in
                if hit then Some (d, Drawing_move) else None
        ) (List.rev !all_annotations_ref)
