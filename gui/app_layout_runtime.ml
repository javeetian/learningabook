(** 应用级 UI 运行时：菜单/工具栏刷新、离屏快照、窗口图标、排版参数应用与延迟/加载。 *)

open Runtime_state
open Left_panel
open Annotation_model
open Ui_colors
open Translate_ui

type host = {
  h_left_align_menu_labels : unit -> unit;
  h_find_app_icon_path : unit -> string option;
  h_do_full_layout : unit -> unit;
  h_render_cur : unit -> unit;
  h_refresh_statusbar : unit -> unit;
  h_refresh_toc : unit -> unit;
}
let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () = match !host_ref with Some h -> h | None -> failwith "app layout host not initialized"
let h_left_align_menu_labels () = (get_host ()).h_left_align_menu_labels ()
let h_find_app_icon_path () = (get_host ()).h_find_app_icon_path ()
let h_do_full_layout () = (get_host ()).h_do_full_layout ()
let h_render_cur () = (get_host ()).h_render_cur ()
let h_refresh_statusbar () = (get_host ()).h_refresh_statusbar ()
let h_refresh_toc () = (get_host ()).h_refresh_toc ()

let refresh_menubar () =
  let open Bogue in
  match !kernel_ref, !menubar_ref, !menu_cbs_ref with
  | Some _kernel, Some old_menu, Some cbs ->
      let new_menu = Menubar.build_menubar cbs in
      let _ = Layout.replace_room ~by:new_menu old_menu in
      menubar_ref := Some new_menu;
      (* 新菜单的弹出层由 Bogue Menu 延迟到 Sync 初始化；在其后统一下拉项左对齐 *)
      Sync.push (fun () -> h_left_align_menu_labels ());
      !relayout_ref ()
  | _ -> ()

(** 语言/主题/阅读模式或窗口宽度变化后重建工具栏 *)
let refresh_toolbar () =
  match !toolbar_room_ref with
  | Some _ ->
      !toolbar_refresh_for_width_ref !toolbar_width_ref;
      !relayout_ref ()
  | None -> ()

let () = do_refresh_menubar := refresh_menubar
let () = do_refresh_toolbar := refresh_toolbar
let () = document_mode_changed_ref := refresh_toolbar
let () = bg_update_ref := (fun () -> h_render_cur (); h_refresh_statusbar (); h_refresh_toc ())

(** 从应用自己的 SDL renderer 把整个布局渲染到离屏纹理并保存 PNG。
    不依赖桌面截图/后缓冲区，锁屏或窗口被遮挡时也能拿到完整画面。 *)
let save_window_snapshot (layout : Bogue.Layout.t) (path : string) : unit =
  (* Bogue.Layout.t 在实现层就是 B_layout.room；公开接口把它抽象掉了。
     这里为了离屏截图做一次同表示转换，不改变运行时对象。 *)
  let room : Bogue__B_layout.room = Obj.magic layout in
  match Bogue__B_snapshot.surface room with
  | None ->
      Printf.eprintf "[Snapshot] cannot render layout\n%!"
  | Some surface ->
      let rc = Tsdl_image.Image.save_png surface path in
      if rc <> 0 then
        Printf.eprintf "[Snapshot] save_png failed (%d): %s\n%!" rc path;
      Tsdl.Sdl.free_surface surface

(** 设置窗口/任务栏图标：从 exe 目录（MSIX/安装版）或仓库根（开发版）
    查找 assets/icons/app.png。 *)
let set_window_icon (layout : Bogue.Layout.t) : unit =
  match Bogue.Layout.window_opt layout with
  | None -> ()
  | Some win ->
      (match h_find_app_icon_path () with
       | Some p ->
           (match Tsdl_image.Image.load p with
            | Ok surface ->
                Tsdl.Sdl.set_window_icon win surface;
                Tsdl.Sdl.free_surface surface
            | Error (`Msg e) ->
                Printf.eprintf "[Icon] cannot load %s: %s\n%!" p e)
       | None -> ())

(** 应用工具栏的排版参数：字体大小重新加载字体，边距/字间距直接重排全书 *)
let apply_layout_params () =
  let target_size = !Menubar.font_size_ref in
  (match !engine_font with
   | Some f when f.Engine.size = target_size -> ()
   | _ ->
       let path = reader_font_path () in
       (try engine_font := Some (Engine.open_font ~size:target_size path)
        with _ ->
          (try
             engine_font := Some (Engine.open_font ~size:target_size Engine.default_font_path)
           with _ -> ())));
  (match !db_ref with
   | Some db ->
       Db.save_setting db "font_size" (string_of_int !Menubar.font_size_ref);
       Db.save_setting db "margin_top" (string_of_int !Menubar.margin_top_ref);
       Db.save_setting db "margin_bottom" (string_of_int !Menubar.margin_bottom_ref);
       Db.save_setting db "margin_left" (string_of_int !Menubar.margin_left_ref);
       Db.save_setting db "margin_right" (string_of_int !Menubar.margin_right_ref);
       Db.save_setting db "char_spacing" (string_of_int !Menubar.char_spacing_ref);
       Db.save_setting db "line_spacing" (string_of_int !Menubar.line_spacing_ref)
   | None -> ());
  h_do_full_layout ();
  h_render_cur ();
  h_refresh_statusbar ();
  h_refresh_toc ();
  !refresh_notes_ref ()

let params_timeout : Bogue.Timeout.t option ref = ref None
let params_pending = ref false
let flush_params_apply () =
  (match !params_timeout with
   | Some t -> Bogue.Timeout.cancel t; params_timeout := None
   | None -> ());
  if !params_pending then begin
    params_pending := false;
    apply_layout_params ()
  end
let schedule_params_apply () =
  params_pending := true;
  (match !params_timeout with
   | Some t -> Bogue.Timeout.cancel t
   | None -> ());
  (* 排版是同步的整书重排，耗时可达数百毫秒；等用户停止输入约 1 秒后再执行，
     避免输入多位数字途中突然重排导致下一个数字卡住；回车或失焦立即应用 *)
  params_timeout := Some (Bogue.Timeout.add 1000 (fun () ->
    params_timeout := None;
    if !params_pending then begin
      params_pending := false;
      apply_layout_params ()
    end))

(** 启动时从数据库读取上次的工具栏排版参数 *)
let load_layout_params (db : Db.t) =
  let load_int key lo hi r =
    match Db.load_setting db key with
    | Some s ->
        (match int_of_string_opt s with
         | Some v when v >= lo && v <= hi -> r := v
         | _ -> ())
    | None -> ()
  in
  load_int "font_size" 8 72 Menubar.font_size_ref;
  load_int "margin_top" 0 100 Menubar.margin_top_ref;
  load_int "margin_bottom" 0 100 Menubar.margin_bottom_ref;
  load_int "margin_left" 0 100 Menubar.margin_left_ref;
  load_int "margin_right" 0 100 Menubar.margin_right_ref;
  load_int "char_spacing" 0 20 Menubar.char_spacing_ref;
  load_int "line_spacing" 0 60 Menubar.line_spacing_ref;
  load_int "brightness" 0 100 Menubar.brightness_ref;
  (match Db.load_setting db "highlight_color" with
   | Some s ->
       (match normalize_highlight_color s with
        | Some c -> current_highlight_color_ref := c
        | None -> ())
   | None -> ());
  (match Db.load_setting db "custom_highlight_color" with
   | Some s ->
       (match normalize_highlight_color s with
        | Some c -> custom_highlight_color_ref := Some c
        | None -> ())
   | None -> ());
  (match Db.load_setting db "translate_target" with
   | Some s ->
       (match Translate.normalize_target_code_input s with
        | Some code -> translate_target_ref := code
        | None -> ())
   | None -> ());
  (match Db.load_setting db "translate_custom_target" with
   | Some s ->
       (match Translate.normalize_target_code_input s with
        | Some code -> translate_custom_target_ref := code
        | None -> translate_custom_target_ref := !translate_target_ref)
   | None -> translate_custom_target_ref := !translate_target_ref);
  (match Db.load_setting db "translate_provider" with
   | Some s when Translate.is_supported_provider s ->
       translate_provider_ref := Translate.normalize_provider s
   | _ -> ());
  (match Db.load_setting db "translate_deepl_key" with
   | Some s -> translate_deepl_key_ref := String.trim s
   | None -> ());
  (match Db.load_setting db "translate_openai_key" with
   | Some s -> translate_openai_key_ref := String.trim s
   | None -> ());
  (match Db.load_setting db "translate_openai_base" with
   | Some s when String.trim s <> "" ->
       translate_openai_base_ref := String.trim s
   | _ -> ());
  (match Db.load_setting db "translate_openai_model" with
   | Some s when String.trim s <> "" ->
       translate_openai_model_ref := String.trim s
   | _ -> ())
