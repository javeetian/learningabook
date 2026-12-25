(** 多标签栏 UI 与交互：标签栏构建、点击切换、拖动重排、拖出标签生成影子窗口、拖到其他窗口合并/新窗口打开。 *)

open Runtime_state
open Tabs_model
open Path_utils
open Left_panel
open Ui_colors
open Ui_theme
open Bogue

external get_window_pos_x : unit -> int = "caml_get_window_pos_x"
external get_window_pos_y : unit -> int = "caml_get_window_pos_y"

type host = {
  h_close_tab : int -> unit;
  h_open_book_from_path : tab_id:int option -> string -> unit;
  h_open_path_in_new_tab : string -> unit;
  h_spawn_new_window : path:string option -> window_pos:(int * int) option -> unit -> bool;
  h_switch_tab_to : int -> unit;
  h_save_current_anchor : unit -> unit;
  h_save_pdf_view_state : unit -> unit;
}

let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () = match !host_ref with Some h -> h | None -> failwith "tabs controller host not initialized"
let h_close_tab a0 = (get_host ()).h_close_tab a0
let h_open_book_from_path ~tab_id path = (get_host ()).h_open_book_from_path ~tab_id path
let h_open_path_in_new_tab a0 = (get_host ()).h_open_path_in_new_tab a0
let h_spawn_new_window ?(path : string option) ?(window_pos : (int * int) option) () =
  (get_host ()).h_spawn_new_window ~path ~window_pos ()
let h_switch_tab_to a0 = (get_host ()).h_switch_tab_to a0
let h_save_current_anchor () = (get_host ()).h_save_current_anchor ()
let h_save_pdf_view_state () = (get_host ()).h_save_pdf_view_state ()

let tab_drag_state_ref : (int * int * int * bool) option ref = ref None
let tab_drag_timer_ref : Timeout.t option ref = ref None
let tab_drag_suppress_click_ref : bool ref = ref false
let tab_dragging_id_ref : int option ref = ref None
let tabs_bar_bounds_ref : (int * (int * int)) list ref = ref []
let tabs_bar_top_ref : int ref = ref 0
let tabs_bar_width_ref = ref 1200
let tabs_bar_h_ref = ref 0
let tab_drag_ghost_ref : (Layout.t * Layout.t) option ref =
  ref None
let tab_drag_ghost_widget_ref : Widget.t option ref = ref None
let tab_drag_ghost_geom_ref : (int * int * int * int) option ref = ref None
let tab_drag_left_pressed () =
  let m, _ = Tsdl.Sdl.get_mouse_state () in
  Int32.logand m Tsdl.Sdl.Button.lmask = Tsdl.Sdl.Button.lmask
let reorder_tab_to_index (id : int) (target_idx : int) =
  let tabs = !reader_tabs_ref in
  let rec remove acc = function
    | [] -> (List.rev acc, None)
    | (t : reader_tab) :: rest ->
        if t.tab_id = id then (List.rev_append acc rest, Some t)
        else remove (t :: acc) rest
  in
  let rest, moved = remove [] tabs in
  match moved with
  | None -> ()
  | Some t ->
      let target_idx = max 0 (min target_idx (List.length rest)) in
      let rec insert i acc = function
        | xs when i <= 0 -> List.rev_append acc (t :: xs)
        | [] -> List.rev (t :: acc)
        | x :: xs -> insert (i - 1) (x :: acc) xs
      in
      reader_tabs_ref := insert target_idx [] rest;
      save_open_tabs_state ()
(* 拖动标签越过相邻标签中线时移动一步；一次跨多格会在后续轮询中继续移动 *)
let apply_tab_drag_reorder (id : int) (x : int) : bool =
  let arr = Array.of_list !tabs_bar_bounds_ref in
  let n = Array.length arr in
  let cur = ref (-1) in
  Array.iteri (fun i (tid, _) -> if tid = id then cur := i) arr;
  if !cur < 0 then false
  else begin
    let target = ref !cur in
    if !cur < n - 1 then begin
      let (_, (nx0, nx1)) = arr.(!cur + 1) in
      if x >= (nx0 + nx1) / 2 then target := !cur + 1
    end;
    if !target = !cur && !cur > 0 then begin
      let (_, (px0, px1)) = arr.(!cur - 1) in
      if x <= (px0 + px1) / 2 then target := !cur - 1
    end;
    if !target <> !cur then begin
      reorder_tab_to_index id !target;
      true
    end else false
  end
(* 指针离开标签栏区域即视为拖出：松开后在新窗口中打开该标签书籍 *)
let tab_drag_pointer_outside (x : int) (y : int) : bool =
  let m = 12 in
  y < !tabs_bar_top_ref - m
  || y > !tabs_bar_top_ref + !tabs_bar_h_ref + m
  || x < -m
  || x > !tabs_bar_width_ref + m
(* 当前窗口左上角的逻辑屏幕坐标（与保存的 window_x/window_y 同一坐标系） *)
let own_window_logical_pos () =
  match !root_layout_ref with
  | None -> (0, 0)
  | Some root ->
      (match Layout.window_opt root with
       | Some win ->
           if !custom_titlebar_active_ref then
             (get_window_pos_x (), get_window_pos_y ())
           else Tsdl.Sdl.get_window_position win
       | None -> (0, 0))
let tab_drag_ghost_size_for (id : int) : int * int =
  let w =
    match List.find_opt (fun (tid, _) -> tid = id) !tabs_bar_bounds_ref with
    | Some (_, (x0, x1)) -> max 64 (min 220 (x1 - x0))
    | None -> 120
  in
  (w, 26)
let destroy_tab_drag_ghost () =
  (match !tab_drag_ghost_ref with
   | Some (popup, screen) ->
       (try Layout.hide ~duration:0 popup with _ -> ());
       (try Layout.hide ~duration:0 screen with _ -> ());
       (match !root_layout_ref with
        | Some root ->
            (try
               let rooms = Layout.get_rooms root in
               let same_room a b =
                 Bogue__B_layout.equal
                   (Obj.magic a : Bogue__B_layout.room)
                   (Obj.magic b : Bogue__B_layout.room)
               in
               let kept =
                 List.filter (fun r ->
                     not (same_room r popup) && not (same_room r screen))
                   rooms
               in
               Layout.set_rooms root ~sync:false kept
             with _ -> ())
        | None -> ())
   | None -> ());
  tab_drag_ghost_ref := None;
  tab_drag_ghost_widget_ref := None;
  tab_drag_ghost_geom_ref := None
let ensure_tab_drag_ghost (id : int) =
  if !tab_drag_ghost_ref = None then
    match !root_layout_ref, tab_by_id id with
    | Some root, Some tab ->
        let theme_mode = current_theme_mode () in
        let theme = Styles.get_theme theme_mode in
        let bar_bg = chrome_bg_rgb () in
        let drag_bg = rgb_mix theme.Styles.accent_color bar_bg 0.52 in
        let text_rgb = theme.Styles.text_color in
        let gw, gh = tab_drag_ghost_size_for id in
        let font = Lazy.force search_result_font in
        let title_text =
          truncate_single_line font ~max_w:(max 8 (gw - 14)) tab.tab_title
        in
        let label =
          Widget.label ~size:12 ~align:Draw.Min
            ~fg:(Draw.opaque text_rgb) title_text
        in
        let label_room =
          Layout.resident ~w:gw ~h:gh label
        in
        let bg_color = Draw.set_alpha 215 drag_bg in
        let popup =
          Layout.tower ~name:"tab_drag_ghost" ~sep:0 ~margins:0
            ~align:Draw.Min ~background:(Layout.color_bg bg_color)
            [label_room]
        in
        Layout.set_shadow popup
          (Some (Style.mk_shadow ~offset:(2, 4) ~size:4 ~width:10
                   ~radius:2 ()));
        let screen = Popup.attach ~show:false root popup in
        Layout.disable_resize popup;
        Layout.disable_resize screen;
        tab_drag_ghost_ref := Some (popup, screen);
        tab_drag_ghost_widget_ref := Some label
    | _ -> ()
let update_tab_drag_ghost (id : int) (x : int) (y : int) =
  ensure_tab_drag_ghost id;
  let gw, gh = tab_drag_ghost_size_for id in
  let root_w, root_h =
    match !root_layout_ref with
    | Some r -> (Layout.width r, Layout.height r)
    | None -> (1000, 800)
  in
  let gx = max 0 (min (max 0 (root_w - gw)) (x - gw / 2)) in
  let gy = max 0 (min (max 0 (root_h - gh)) (y - 12)) in
  let first = !tab_drag_ghost_geom_ref = None in
  tab_drag_ghost_geom_ref := Some (gx, gy, gw, gh);
  match !tab_drag_ghost_ref with
  | Some (popup, screen) ->
      (try Layout.setx popup gx with _ -> ());
      (try Layout.sety popup gy with _ -> ());
      if first then begin
        (try Layout.show ~duration:0 screen with _ -> ());
        (try Layout.show ~duration:0 popup with _ -> ())
      end;
      (match !tab_drag_ghost_widget_ref with
       | Some w -> (try Widget.update w with _ -> ())
       | None -> ())
  | None -> ()
(* 拖出新窗口的落点：与虚拟影子同一位置换算为逻辑屏幕坐标并限制在屏幕内 *)
let tab_drag_new_window_pos (id : int) (x : int) (y : int)
    : (int * int) option =
  match !root_layout_ref with
  | None -> None
  | Some root ->
      let win_opt = Layout.window_opt root in
      let win_x, win_y = own_window_logical_pos () in
      let root_w = max 1 (Layout.width root) in
      let root_h = max 1 (Layout.height root) in
      let scale_x, scale_y =
        match win_opt with
        | Some win ->
            let sw, sh = Tsdl.Sdl.get_window_size win in
            (max 0.01 (float (max 1 sw) /. float root_w),
             max 0.01 (float (max 1 sh) /. float root_h))
        | None -> (1.0, 1.0)
      in
      let gw, _ = tab_drag_ghost_size_for id in
      let desired_x = win_x + x - gw / 2 in
      let desired_y = win_y + y - 12 in
      let bounds =
        let n =
          match Tsdl.Sdl.get_num_video_displays () with
          | Ok n -> n
          | Error _ -> 0
        in
        let rec collect i acc =
          if i >= n then List.rev acc
          else
            match Tsdl.Sdl.get_display_bounds i with
            | Ok r ->
                let rx = Tsdl.Sdl.Rect.x r and ry = Tsdl.Sdl.Rect.y r
                and rw = Tsdl.Sdl.Rect.w r and rh = Tsdl.Sdl.Rect.h r in
                let lx = int_of_float (Float.round (float rx /. scale_x)) in
                let ly = int_of_float (Float.round (float ry /. scale_y)) in
                let lw = int_of_float (Float.round (float rw /. scale_x)) in
                let lh = int_of_float (Float.round (float rh /. scale_y)) in
                collect (i + 1)
                  ((lx, ly, max root_w lw, max root_h lh) :: acc)
            | Error _ -> collect (i + 1) acc
        in
        collect 0 []
      in
      let contains (bx, by, bw, bh) =
        desired_x >= bx && desired_x <= bx + bw
        && desired_y >= by && desired_y <= by + bh
      in
      let bx, by, bw, bh =
        match bounds with
        | [] ->
            (0, 0, max root_w (desired_x + root_w),
             max root_h (desired_y + root_h))
        | first :: _ ->
            (match List.find_opt contains bounds with
             | Some b -> b
             | None -> first)
      in
      let nx = max bx (min (max bx (bx + bw - root_w)) desired_x) in
      let ny = max by (min (max by (by + bh - root_h)) desired_y) in
      Some (nx, ny)
(* 跨窗口标签合并：每个窗口在数据目录发布自己的标签栏屏幕区域，并轮询发给自己的合并请求 *)
let window_presence_last_write_ref = ref 0.0
let window_presence_last_geom_ref = ref (-1, -1, -1, -1)
let update_window_presence () =
  match !root_layout_ref with
  | None -> ()
  | Some root ->
      let win_x, win_y = own_window_logical_pos () in
      let root_w = max 1 (Layout.width root) in
      let tab_h = max 1 !tabs_bar_h_ref in
      let geom = (win_x, win_y + !tabs_bar_top_ref, root_w, tab_h) in
      let now = Unix.gettimeofday () in
      if geom <> !window_presence_last_geom_ref
         || now -. !window_presence_last_write_ref >= 0.8 then begin
        let tx, ty, tw, th = geom in
        let json =
          Yojson.Basic.to_string
            (`Assoc [
                ("ts", `Float now);
                ("tab_x", `Int tx);
                ("tab_y", `Int ty);
                ("tab_w", `Int tw);
                ("tab_h", `Int th);
              ])
        in
        (try write_file_atomic (window_presence_file_for (Unix.getpid ())) json
         with _ -> ());
        window_presence_last_geom_ref := geom;
        window_presence_last_write_ref := now
      end
let find_tab_drop_target (global_x : int) (global_y : int) : int option =
  let data_dir = Engine.get_data_dir () in
  let my_pid = Unix.getpid () in
  let now = Unix.gettimeofday () in
  let starts_with p s =
    String.length s >= String.length p
    && String.sub s 0 (String.length p) = p
  in
  let ends_with p s =
    String.length s >= String.length p
    && String.sub s (String.length s - String.length p) (String.length p) = p
  in
  let find_pid name =
    let pre = "window_presence_" and suf = ".json" in
    if starts_with pre name && ends_with suf name then
      let mid =
        String.sub name (String.length pre)
          (String.length name - String.length pre - String.length suf)
      in
      int_of_string_opt mid
    else None
  in
  let best = ref None in
  (try
     Array.iter (fun name ->
       match find_pid name with
       | Some pid when pid <> my_pid ->
           let p = Filename.concat data_dir name in
           (try
              if Sys.file_exists p then begin
                let ic = open_in_bin p in
                let len = in_channel_length ic in
                let raw = really_input_string ic len in
                close_in ic;
                match Yojson.Basic.from_string raw with
                | `Assoc fields ->
                    let fnum k =
                      match List.assoc_opt k fields with
                      | Some (`Float f) -> Some f
                      | Some (`Int i) -> Some (float_of_int i)
                      | _ -> None
                    in
                    let inum k =
                      match List.assoc_opt k fields with
                      | Some (`Int i) -> Some i
                      | Some (`Float f) -> Some (int_of_float f)
                      | _ -> None
                    in
                    (match fnum "ts", inum "tab_x", inum "tab_y",
                           inum "tab_w", inum "tab_h" with
                     | Some ts, Some tx, Some ty, Some tw, Some th
                       when now -. ts < 3.0 ->
                         let m = 6 in
                         if global_x >= tx - m && global_x <= tx + tw + m
                            && global_y >= ty - m && global_y <= ty + th + m
                         then
                           (match !best with
                            | None -> best := Some (pid, ts)
                            | Some (_, old_ts) when ts > old_ts ->
                                best := Some (pid, ts)
                            | _ -> ())
                     | _ -> ())
                | _ -> ()
              end
            with _ -> ())
       | _ -> ()) (Sys.readdir data_dir)
   with _ -> ());
  match !best with Some (pid, _) -> Some pid | None -> None
let poll_tab_merge_request () =
  let req = window_merge_request_file_for (Unix.getpid ()) in
  if Sys.file_exists req then begin
    let raw =
      try
        let ic = open_in_bin req in
        let len = in_channel_length ic in
        let s = really_input_string ic len in
        close_in ic;
        Some s
      with _ -> None
    in
    (match raw with
     | Some raw ->
         let parsed =
           try
             match Yojson.Basic.from_string raw with
             | `Assoc fields ->
                 let path =
                   match List.assoc_opt "path" fields with
                   | Some (`String s) -> Some s
                   | _ -> None
                 in
                 let ts =
                   match List.assoc_opt "ts" fields with
                   | Some (`Float f) -> f
                   | Some (`Int i) -> float_of_int i
                   | _ -> 0.0
                 in
                 (match path with Some p -> Some (p, ts) | None -> None)
             | _ -> None
           with _ -> None
         in
         (try Sys.remove req with _ -> ());
         (match parsed with
          | Some (path, ts) when Unix.gettimeofday () -. ts < 5.0 ->
              let path = normalize_path path in
              if Sys.file_exists path && not (Sys.is_directory path) then
                (try h_open_path_in_new_tab path with _ -> ())
          | _ -> ())
     | None -> ())
  end
let write_merge_request (target_pid : int) (path : string)
    (global_x : int) (global_y : int) : bool =
  let req = window_merge_request_file_for target_pid in
  let json =
    Yojson.Basic.to_string
      (`Assoc [
          ("path", `String path);
          ("x", `Int global_x);
          ("y", `Int global_y);
          ("ts", `Float (Unix.gettimeofday ()));
          ("source_pid", `Int (Unix.getpid ()));
        ])
  in
  try
    write_file_atomic req json;
    true
  with _ -> false
let wait_merge_request_consumed (target_pid : int) : bool =
  let req = window_merge_request_file_for target_pid in
  let deadline = Unix.gettimeofday () +. 1.0 in
  let rec loop () =
    if not (Sys.file_exists req) then true
    else if Unix.gettimeofday () >= deadline then false
    else begin
      (try Unix.sleepf 0.02 with _ -> ());
      loop ()
    end
  in
  loop ()
let () = window_presence_poll_ref := (fun () ->
  (try update_window_presence () with _ -> ());
  (try poll_tab_merge_request () with _ -> ()))
let detach_tab_to_new_window (id : int) (drop_x : int) (drop_y : int) =
  match tab_by_id id with
  | None -> ()
  | Some tab ->
      let tabs = !reader_tabs_ref in
      let count = List.length tabs in
      let save_active_state () =
        (try h_save_current_anchor () with _ -> ());
        (try h_save_pdf_view_state () with _ -> ())
      in
      let pos_opt = tab_drag_new_window_pos id drop_x drop_y in
      let spawn_for_tab () =
        match pos_opt with
        | Some (x, y) ->
            h_spawn_new_window ~path:tab.tab_path ~window_pos:(x, y) ()
        | None -> h_spawn_new_window ~path:tab.tab_path ()
      in
      if count <= 1 then begin
        save_active_state ();
        if spawn_for_tab () then begin
          save_open_tabs_state ();
          Trigger.push_quit ()
        end else
          !refresh_tabs_bar_ref ()
      end else begin
        let idx =
          let rec find i = function
            | [] -> -1
            | (t : reader_tab) :: rest ->
                if t.tab_id = id then i else find (i + 1) rest
          in
          find 0 tabs
        in
        let was_active = id = !active_tab_id_ref in
        if was_active then save_active_state ();
        if spawn_for_tab () then begin
          reader_tabs_ref :=
            List.filter (fun (t : reader_tab) -> t.tab_id <> id)
              !reader_tabs_ref;
          if was_active then begin
            let remaining = !reader_tabs_ref in
            if remaining <> [] then begin
              let next_tab =
                List.nth remaining (min idx (List.length remaining - 1))
              in
              active_tab_id_ref := next_tab.tab_id;
              save_open_tabs_state ();
              !refresh_tabs_bar_ref ();
              h_open_book_from_path ~tab_id:(Some next_tab.tab_id)
                next_tab.tab_path
            end
          end else begin
            save_open_tabs_state ();
            !refresh_tabs_bar_ref ()
          end
        end else
          !refresh_tabs_bar_ref ()
      end
(* 把标签合并到另一个窗口的标签栏：写入请求并等待目标窗口接收后移除源标签/关闭单标签窗口 *)
let merge_tab_into_window (id : int) (target_pid : int)
    (drop_x : int) (drop_y : int) =
  match tab_by_id id with
  | None -> ()
  | Some tab ->
      let was_active = id = !active_tab_id_ref in
      let save_active_state () =
        (try h_save_current_anchor () with _ -> ());
        (try h_save_pdf_view_state () with _ -> ())
      in
      if was_active then save_active_state ();
      let wx, wy = own_window_logical_pos () in
      if write_merge_request target_pid tab.tab_path (wx + drop_x) (wy + drop_y)
      then begin
        let accepted = wait_merge_request_consumed target_pid in
        if not accepted then
          (try Sys.remove (window_merge_request_file_for target_pid)
           with _ -> ());
        if accepted then begin
          let tabs = !reader_tabs_ref in
          let count = List.length tabs in
          if count <= 1 then begin
            save_open_tabs_state ();
            Trigger.push_quit ()
          end else begin
            let idx =
              let rec find i = function
                | [] -> -1
                | (t : reader_tab) :: rest ->
                    if t.tab_id = id then i else find (i + 1) rest
              in
              find 0 tabs
            in
            reader_tabs_ref :=
              List.filter (fun (t : reader_tab) -> t.tab_id <> id)
                !reader_tabs_ref;
            if was_active then begin
              let remaining = !reader_tabs_ref in
              if remaining <> [] then begin
                let next_tab =
                  List.nth remaining (min idx (List.length remaining - 1))
                in
                active_tab_id_ref := next_tab.tab_id;
                save_open_tabs_state ();
                !refresh_tabs_bar_ref ();
                h_open_book_from_path ~tab_id:(Some next_tab.tab_id)
                  next_tab.tab_path
              end
            end else begin
              save_open_tabs_state ();
              !refresh_tabs_bar_ref ()
            end
          end
        end else
          !refresh_tabs_bar_ref ()
      end else
        !refresh_tabs_bar_ref ()
let rec tab_drag_tick () =
  tab_drag_timer_ref := None;
  match !tab_drag_state_ref with
  | None -> ()
  | Some (id, start_x, start_y, moved) ->
      let x, y = Mouse.pos () in
      let pressed = tab_drag_left_pressed () in
      let moved =
        moved
        || Float.abs (float_of_int (x - start_x)) > 6.0
        || Float.abs (float_of_int (y - start_y)) > 6.0
      in
      if pressed then begin
        if moved then begin
          tab_drag_suppress_click_ref := true;
          let highlight_changed = !tab_dragging_id_ref <> Some id in
          if highlight_changed then tab_dragging_id_ref := Some id;
          update_tab_drag_ghost id x y;
          let reordered =
            if tab_drag_pointer_outside x y then false
            else apply_tab_drag_reorder id x
          in
          tab_drag_state_ref := Some (id, start_x, start_y, moved);
          if highlight_changed || reordered then
            !refresh_tabs_bar_ref ()
        end;
        tab_drag_timer_ref := Some (Timeout.add 16 tab_drag_tick)
      end else begin
        tab_drag_state_ref := None;
        let had_highlight = !tab_dragging_id_ref <> None in
        let outside = tab_drag_pointer_outside x y in
        tab_dragging_id_ref := None;
        destroy_tab_drag_ghost ();
        if moved then begin
          tab_drag_suppress_click_ref := true;
          if outside then begin
            let wx, wy = own_window_logical_pos () in
            match find_tab_drop_target (wx + x) (wy + y) with
            | Some target_pid -> merge_tab_into_window id target_pid x y
            | None -> detach_tab_to_new_window id x y
          end else begin
            ignore (apply_tab_drag_reorder id x);
            save_open_tabs_state ();
            !refresh_tabs_bar_ref ()
          end
        end else if had_highlight then
          !refresh_tabs_bar_ref ()
      end
(* ── 标签栏书名悬停提示 ──
   当书名因标签宽度不足被截断时，鼠标在标签上停留片刻后显示完整书名提示；
   提示按窗口宽度自动折行，移开、点击、拖动或重建标签栏时隐藏。 *)
let tab_tooltip_delay_ms = 1500
let tab_tooltip_poll_ms = 50
let tab_tooltip_hover_id_ref : int option ref = ref None
let tab_tooltip_timer_ref : Timeout.t option ref = ref None
let tab_tooltip_hover_gen = ref 0
let tab_tooltip_layout_ref : Layout.t option ref = ref None

let tab_bounds_of_id (id : int) : (int * int) option =
  match List.find_opt (fun (tid, _) -> tid = id) !tabs_bar_bounds_ref with
  | Some (_, xb) -> Some xb
  | None -> None

let pointer_in_tab (id : int) : bool =
  match tab_bounds_of_id id with
  | None -> false
  | Some (x0, x1) ->
      let x, y = Mouse.pos () in
      x >= x0 - 2 && x <= x1 + 2
      && y >= !tabs_bar_top_ref
      && y <= !tabs_bar_top_ref + !tabs_bar_h_ref

let cancel_tab_tooltip_timer () =
  (match !tab_tooltip_timer_ref with
   | Some t -> (try Timeout.cancel t with _ -> ())
   | None -> ());
  tab_tooltip_timer_ref := None

let destroy_tab_tooltip () =
  match !tab_tooltip_layout_ref with
  | None -> ()
  | Some tooltip ->
      (try Layout.set_show tooltip false with _ -> ());
      (match !root_layout_ref with
       | None -> ()
       | Some root ->
           (try
              let rooms = Layout.get_rooms root in
              let same_room a b =
                Bogue__B_layout.equal
                  (Obj.magic a : Bogue__B_layout.room)
                  (Obj.magic b : Bogue__B_layout.room)
              in
              let kept =
                List.filter (fun r -> not (same_room r tooltip)) rooms
              in
              Layout.set_rooms root ~sync:false kept
            with _ -> ()));
  tab_tooltip_layout_ref := None

let hide_tab_tooltip () =
  cancel_tab_tooltip_timer ();
  tab_tooltip_hover_id_ref := None;
  incr tab_tooltip_hover_gen;
  destroy_tab_tooltip ()

(* 超长且无空格的连续文本按字符宽度硬换行，保证提示框内能显示完整书名 *)
let split_tab_tooltip_line (font : Engine.font) ~(max_w : int)
    (line : string) : string list =
  if Engine.display_width font ~char_spacing:0 line <= max_w then [line]
  else begin
    let result = ref [] in
    let buf = Buffer.create 64 in
    let flush () =
      if Buffer.length buf > 0 then begin
        result := Buffer.contents buf :: !result;
        Buffer.clear buf
      end
    in
    let n = String.length line in
    let i = ref 0 in
    while !i < n do
      let dec = String.get_utf_8_uchar line !i in
      let len = max 1 (Uchar.utf_decode_length dec) in
      let ch = String.sub line !i len in
      if ch = "\n" then flush ()
      else begin
        Buffer.add_string buf ch;
        if Engine.display_width font ~char_spacing:0 (Buffer.contents buf)
           > max_w then begin
          Buffer.truncate buf (Buffer.length buf - len);
          flush ();
          Buffer.add_string buf ch
        end
      end;
      i := !i + len
    done;
    flush ();
    List.rev !result
  end

let build_tab_tooltip (root : Layout.t) (tab : reader_tab) : Layout.t =
  let theme_mode = current_theme_mode () in
  let theme = Styles.get_theme theme_mode in
  let bg = theme.Styles.sidebar_bg in
  let fg = theme.Styles.text_color in
  let font = Lazy.force search_result_font in
  let root_w = max 100 (Layout.width root) in
  let max_total_w = min 420 (max 140 (root_w - 16)) in
  let inner_max = max 60 (max_total_w - 20) in
  let title = tab.tab_title in
  let full_w = Engine.display_width font ~char_spacing:0 title in
  let lines =
    if full_w <= inner_max then [title]
    else
      let wrapped =
        Ui_fallback_text.wrap_cjk ~max_units:(max 16 (inner_max / 8)) title
      in
      let ls =
        String.split_on_char '\n' wrapped |> List.filter (fun l -> l <> "")
      in
      let base = if ls = [] then [title] else ls in
      List.concat_map
        (split_tab_tooltip_line font ~max_w:inner_max) base
  in
  let widest =
    List.fold_left (fun acc line ->
      max acc (Engine.display_width font ~char_spacing:0 line)) 0 lines
  in
  let text_w =
    if List.length lines = 1 && full_w <= inner_max then max 24 (full_w + 2)
    else max 24 (min inner_max (widest + 8))
  in
  let line_h = 18 in
  let rooms =
    List.map (fun line ->
      Layout.resident ~w:text_w ~h:line_h
        (Widget.label ~size:12 ~align:Draw.Min
           ~fg:(Draw.opaque fg) line)) lines
  in
  let tooltip =
    Layout.tower ~name:"tab_title_tooltip" ~sep:0 ~hmargin:8 ~vmargin:6
      ~align:Draw.Min ~background:(Layout.opaque_bg bg) rooms
  in
  Layout.set_shadow tooltip
    (Some (Style.mk_shadow ~offset:(1, 3) ~size:4 ~width:8 ~radius:3 ()));
  Layout.disable_resize tooltip;
  tooltip

let rec show_tab_tooltip (id : int) : unit =
  match !root_layout_ref, tab_by_id id with
  | Some root, Some tab when pointer_in_tab id ->
      destroy_tab_tooltip ();
      let tooltip = build_tab_tooltip root tab in
      let tw = Layout.width tooltip in
      let x0 =
        match tab_bounds_of_id id with
        | Some (a, _) -> a
        | None -> 4
      in
      let root_w = Layout.width root in
      let x = max 4 (min x0 (max 4 (root_w - tw - 4))) in
      let y = !tabs_bar_top_ref + !tabs_bar_h_ref + 2 in
      (try
         Bogue__B_popup.attach_on_top
           (Obj.magic root : Bogue__B_layout.room)
           (Obj.magic tooltip : Bogue__B_layout.room);
         Layout.setx tooltip x;
         Layout.sety tooltip y;
         Layout.disable_resize tooltip;
         Layout.fade_in ~duration:150 tooltip;
         tab_tooltip_layout_ref := Some tooltip
       with _ -> ());
      tab_tooltip_timer_ref :=
        Some (Timeout.add tab_tooltip_poll_ms
                (fun () -> tab_tooltip_poll_tick id))
  | _ -> ()
and tab_tooltip_poll_tick (id : int) : unit =
  tab_tooltip_timer_ref := None;
  let still_hover =
    !tab_tooltip_hover_id_ref = Some id
    && tab_by_id id <> None
    && pointer_in_tab id
    && not (tab_drag_left_pressed ())
    && !tab_drag_state_ref = None
  in
  if still_hover then
    tab_tooltip_timer_ref :=
      Some (Timeout.add tab_tooltip_poll_ms
              (fun () -> tab_tooltip_poll_tick id))
  else
    hide_tab_tooltip ()

let schedule_tab_tooltip (id : int) : unit =
  cancel_tab_tooltip_timer ();
  destroy_tab_tooltip ();
  incr tab_tooltip_hover_gen;
  let gen = !tab_tooltip_hover_gen in
  tab_tooltip_hover_id_ref := Some id;
  tab_tooltip_timer_ref :=
    Some (Timeout.add tab_tooltip_delay_ms (fun () ->
      tab_tooltip_timer_ref := None;
      if !tab_tooltip_hover_id_ref = Some id
         && !tab_tooltip_hover_gen = gen
         && !tab_drag_state_ref = None
         && not (tab_drag_left_pressed ())
         && pointer_in_tab id
      then show_tab_tooltip id
      else if !tab_tooltip_hover_gen = gen then
        tab_tooltip_hover_id_ref := None))

let start_tab_drag (id : int) (x : int) (y : int) =
  hide_tab_tooltip ();
  tab_drag_suppress_click_ref := false;
  destroy_tab_drag_ghost ();
  (match !tab_drag_timer_ref with
   | Some t -> Timeout.cancel t; tab_drag_timer_ref := None
   | None -> ());
  tab_drag_state_ref := Some (id, x, y, false);
  tab_drag_timer_ref := Some (Timeout.add 16 tab_drag_tick)

(* ── 多标签页栏 ── *)
let build_tabs_bar ~(width : int) () : Layout.t =
  let theme_mode = current_theme_mode () in
  let theme = Styles.get_theme theme_mode in
  let bar_bg = chrome_bg_rgb () in
  let line_rgb = chrome_line_rgb () in
  let active_bg = rgb_mix theme.Styles.accent_color bar_bg 0.28 in
  let active_hover = rgb_mix theme.Styles.accent_color bar_bg 0.36 in
  let active_press = rgb_mix theme.Styles.accent_color bar_bg 0.45 in
  let inactive_bg = rgb_mix theme.Styles.sidebar_bg bar_bg 0.65 in
  let hover_bg = rgb_mix theme.Styles.accent_color bar_bg 0.14 in
  let drag_bg = rgb_mix theme.Styles.accent_color bar_bg 0.52 in
  let drag_border = theme.Styles.accent_color in
  let text_rgb = theme.Styles.text_color in
  let muted_rgb = rgb_mix text_rgb bar_bg 0.45 in
  let tabs = !reader_tabs_ref in
  let n = List.length tabs in
  let plus_w = 28 in
  let gap = 3 in
  let avail = max 120 (width - 12 - plus_w) in
  let tab_w =
    if n <= 0 then 0
    else max 56 (min 170 ((avail - gap * max 0 (n - 1)) / n))
  in
  let close_w = if n > 1 then 20 else 0 in
  let title_w = max 24 (tab_w - close_w - 4) in
  let tab_room_w = title_w + close_w in
  let bounds =
    let x = ref 4 in
    List.map (fun (tab : reader_tab) ->
      let b = (tab.tab_id, (!x, !x + tab_room_w)) in
      x := !x + tab_room_w + gap;
      b) tabs
  in
  tabs_bar_bounds_ref := bounds;
  let make_tab (tab : reader_tab) =
    let active = tab.tab_id = !active_tab_id_ref in
    let dragging = !tab_dragging_id_ref = Some tab.tab_id in
    let bg =
      if dragging then drag_bg
      else if active then active_bg
      else inactive_bg
    in
    let fg = if active || dragging then text_rgb else muted_rgb in
    let title_text =
      let font = Lazy.force search_result_font in
      truncate_single_line font ~max_w:(max 8 (title_w - 10)) tab.tab_title
    in
    let title_truncated =
      title_text <> tab.tab_title && String.trim tab.tab_title <> ""
    in
    let title_lbl =
      Widget.label ~size:12 ~align:Draw.Min ~fg:(Draw.opaque fg) title_text
    in
    let title_btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label title_lbl)
        ~bg_on:(Style.opaque_bg
                  (if dragging then drag_bg
                   else if active then active_press else hover_bg))
        ~bg_off:(Style.opaque_bg bg)
        ~bg_over:(Some (Style.opaque_bg
                          (if dragging then drag_bg
                           else if active then active_hover else hover_bg)))
        ~border_color:(Draw.opaque (if dragging then drag_border else line_rgb))
        ~action:(fun _ ->
          if not !tab_drag_suppress_click_ref then h_switch_tab_to tab.tab_id)
        ""
    in
    Widget.add_connection title_btn
      (Widget.connect_main title_btn title_btn
         (fun _ _ ev ->
           match Trigger.event_kind ev with
           | `Mouse_button_down
             when Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button = 1 ->
               let x, y = Mouse.pos () in
               start_tab_drag tab.tab_id x y
           | `Finger_down ->
               let x, y = Mouse.pos () in
               start_tab_drag tab.tab_id x y
           | _ -> ())
         Trigger.buttons_down);
    if title_truncated then begin
      Widget.add_connection title_btn
        (Widget.connect_main title_btn title_btn
           (fun _ _ _ -> schedule_tab_tooltip tab.tab_id)
           [Trigger.mouse_enter]);
      Widget.add_connection title_btn
        (Widget.connect_main title_btn title_btn
           (fun _ _ _ -> hide_tab_tooltip ())
           [Trigger.mouse_leave])
    end;
    let title_room =
      Layout.resident ~name:("tab_title_" ^ string_of_int tab.tab_id)
        ~w:title_w ~h:24 title_btn
    in
    let close_rooms =
      if n > 1 then
        let x_lbl = Widget.label ~size:12 ~fg:(Draw.opaque fg) "×" in
        let x_btn =
          Widget.button ~kind:Button.Trigger
            ~label:(Widget.get_label x_lbl)
            ~bg_on:(Style.opaque_bg bg)
            ~bg_off:(Style.opaque_bg bg)
            ~bg_over:(Some (Style.opaque_bg (rgb_mix (200, 70, 70) bar_bg 0.35)))
            ~border_color:(Draw.opaque line_rgb)
            ~action:(fun _ -> hide_tab_tooltip (); h_close_tab tab.tab_id) ""
        in
        [Layout.resident ~w:20 ~h:24 x_btn]
      else []
    in
    Layout.flat ~name:("tab_" ^ string_of_int tab.tab_id)
      ~sep:0 ~margins:0 ~background:(Layout.opaque_bg bg)
      (title_room :: close_rooms)
  in
  let plus_lbl = Widget.label ~size:15 ~fg:(Draw.opaque muted_rgb) "+" in
  let plus_btn =
    Widget.button ~kind:Button.Trigger
      ~label:(Widget.get_label plus_lbl)
      ~bg_on:(Style.opaque_bg hover_bg)
      ~bg_off:(Style.opaque_bg bar_bg)
      ~bg_over:(Some (Style.opaque_bg hover_bg))
      ~border_color:(Draw.opaque line_rgb)
      ~action:(fun _ -> !new_tab_dialog_ref ()) "+"
  in
  let plus_room = Layout.resident ~w:plus_w ~h:24 plus_btn in
  let row =
    Layout.flat ~name:"tabs_row" ~sep:gap ~hmargin:4 ~vmargin:3
      ~align:Draw.Min ~background:(Layout.opaque_bg bar_bg)
      (List.map make_tab tabs @ [plus_room])
  in
  Layout.disable_resize row;
  let line_w = max 1 width in
  let line =
    Layout.resident ~w:line_w ~h:1
      (Widget.box ~w:line_w ~h:1
         ~style:(Style.of_bg (Style.opaque_bg line_rgb)) ())
  in
  let bar =
    Layout.tower ~name:"tabs_bar" ~sep:0 ~margins:0 ~align:Draw.Min
      ~background:(Layout.opaque_bg bar_bg) [row; line]
  in
  Layout.disable_resize bar;
  bar
let tabs_bar_ref : Layout.t option ref = ref None
let get_tabs_bar () =
  match !tabs_bar_ref with
  | Some b -> b
  | None -> Layout.empty ~w:1 ~h:1 ()
let init_tabs_bar ~(width : int) =
  let bar = build_tabs_bar ~width () in
  tabs_bar_ref := Some bar;
  tabs_bar_width_ref := width;
  tabs_bar_h_ref := Layout.height bar
let rebuild_tabs_bar_for_width (w : int) =
  match !tabs_bar_ref with
  | None -> init_tabs_bar ~width:w
  | Some old ->
      let new_bar = build_tabs_bar ~width:w () in
      let ok = Layout.replace_room ~by:new_bar old in
      if ok then begin
        tabs_bar_ref := Some new_bar;
        tabs_bar_width_ref := w;
        tabs_bar_h_ref := Layout.height new_bar;
        Layout.disable_resize new_bar
      end
let refresh_tabs_bar () =
  hide_tab_tooltip ();
  try
    rebuild_tabs_bar_for_width !tabs_bar_width_ref;
    !relayout_ref ();
    (* 新标签栏替换后立即刷新命中几何，避免刚切完标签就按下拖动时鼠标仍命中旧房间 *)
    (try Bogue__B_layout.update_current_geom (Obj.magic (get_tabs_bar ()))
     with _ -> ())
  with _ -> ()
let () = refresh_tabs_bar_ref := refresh_tabs_bar
