(** GUI / Kernel 插件管理弹窗：列出已注册插件的名称、版本、说明与启用状态，
    点击切换启用/禁用并持久化到 settings，同时刷新菜单/工具栏/侧栏。 *)

open Ui_dialogs

(** 查看外部插件日志末尾若干行 *)
let show_log_dialog (p : External_plugins.plugin_summary) : unit =
  let open Bogue in
  let c = dialog_colors () in
  let w = 620 in
  let content_w = w - 40 in
  let label_w = content_w - 24 in
  let title_text =
    Locale.tr "plugin.log_title" ^ " — " ^ p.External_plugins.s_name
  in
  let title =
    Layout.resident ~w:label_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) title_text)
  in
  let log_text =
    match External_plugins.plugin_log_path p.External_plugins.s_id with
    | Some path -> External_plugins.read_log_tail ~max_lines:200 path
    | None -> ""
  in
  let has_log = String.trim log_text <> "" in
  let body_text =
    if has_log then log_text else Locale.tr "plugin.log_empty"
  in
  let lines_rooms =
    wrapped_label_rooms ~w:label_w ~size:11 ~line_h:15
      ~fg:(if has_log then c.dc_text else c.dc_muted) body_text
  in
  let content =
    Layout.tower ~name:"plugin_log_content" ~sep:2 ~margins:0
      ~align:Draw.Min lines_rooms
  in
  let approx_h = List.length lines_rooms * 16 in
  let log_room =
    if approx_h > 380 then
      Layout.make_clip ~w:content_w ~h:380 ~scrollbar:true content
    else content
  in
  Layout.disable_resize log_room;
  let close_label = Locale.tr "font.close" in
  let close_w = dialog_button_width ~min_w:96 close_label in
  let close_btn =
    make_dialog_button ~w:close_w ~h:30 ~text:close_label ~primary:false
      ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"plugin_log_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(max 0 (content_w - close_w)) ~h:30 ();
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"plugin_log_popup" ~sep:8 ~hmargin:20 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c)
      [title; dialog_separator ~w:content_w ~color:c.dc_line;
       log_room; footer]
  in
  show_modal popup

let rec show ~(kernel : Kernel.t option)
    ~(save_setting : string -> string -> unit)
    ~(on_change : unit -> unit) () : unit =
  let open Bogue in
  let c = dialog_colors () in
  let w = 560 in
  let content_w = w - 40 in
  let row_w = content_w - 10 in
  let localize key fallback =
    match key with
    | Some k when Locale.has_key k -> Locale.tr k
    | _ -> fallback
  in
  let gui_plugins =
    Gui_plugin_registry.list_plugins_detailed Gui_plugin_registry.default
    |> List.map (fun (name, version, desc, name_key, desc_key, core, enabled) ->
         let display_name = localize name_key name in
         let description = localize desc_key desc in
         (true, name, display_name, version, description, core, enabled))
  in
  let kernel_plugins =
    match kernel with
    | None -> []
    | Some k ->
        Kernel.list_plugins_detailed k
        |> List.map (fun (name, version, desc, name_key, desc_key, enabled) ->
             let display_name = localize name_key name in
             let description = localize desc_key desc in
             (false, name, display_name, version, description, false, enabled))
  in
  let external_plugins = External_plugins.list_plugins () in
  let toggle is_gui name enabled =
    let next = not enabled in
    if is_gui then
      Gui_plugin_registry.set_enabled_persistent Gui_plugin_registry.default
        ~save_setting name next
    else
      (match kernel with
       | Some k -> Kernel.set_enabled_persistent k ~save_setting name next
       | None -> ());
    (try on_change () with _ -> ());
    close_modal ();
    show ~kernel ~save_setting ~on_change ()
  in
  let show_permission_dialog (p : External_plugins.plugin_summary) =
    let w = 460 in
    let cw = w - 40 in
    let title =
      Layout.resident ~w:cw ~h:26
        (Widget.label ~size:17 ~align:Draw.Min
           ~fg:(Draw.opaque c.dc_text) p.External_plugins.s_name)
    in
    let intro =
      wrapped_label_rooms ~w:cw ~size:13 ~line_h:20
        ~fg:c.dc_text (Locale.tr "plugin.permissions_intro")
    in
    let perms_text =
      String.concat "\n"
        (List.map (fun perm -> "• " ^ perm) p.External_plugins.s_permissions)
    in
    let perms_rooms =
      wrapped_label_rooms ~w:cw ~size:12 ~line_h:18
        ~fg:c.dc_muted perms_text
    in
    let allow_label = Locale.tr "plugin.permissions_allow" in
    let cancel_label = Locale.tr "font.cancel" in
    let allow_w = dialog_button_width ~min_w:120 allow_label in
    let cancel_w = dialog_button_width ~min_w:88 cancel_label in
    let allow_btn =
      make_dialog_button ~w:allow_w ~h:30 ~text:allow_label ~primary:true
        ~action:(fun () ->
          ignore (External_plugins.grant_permissions ~save_setting
                    p.External_plugins.s_id);
          External_plugins.set_enabled_persistent ~save_setting
            p.External_plugins.s_id true;
          (try on_change () with _ -> ());
          close_modal ();
          show ~kernel ~save_setting ~on_change ())
    in
    let cancel_btn =
      make_dialog_button ~w:cancel_w ~h:30 ~text:cancel_label ~primary:false
        ~action:(fun () ->
          close_modal ();
          show ~kernel ~save_setting ~on_change ())
    in
    let footer =
      Layout.flat ~name:"plugin_permission_footer" ~sep:8 ~margins:0 [
        Layout.empty ~w:(max 0 (cw - allow_w - cancel_w - 8)) ~h:30 ();
        allow_btn;
        cancel_btn;
      ]
    in
    let popup =
      Layout.tower ~name:"plugin_permission_popup" ~sep:8 ~hmargin:20 ~vmargin:14
        ~align:Draw.Min ~background:(dialog_card_background c)
        ([title; dialog_separator ~w:cw ~color:c.dc_line]
         @ intro @ perms_rooms @ [footer])
    in
    show_modal popup
  in
  let toggle_external (p : External_plugins.plugin_summary) enabled =
    if (not enabled) && not p.External_plugins.s_consent_ok
       && p.External_plugins.s_permissions <> [] then
      show_permission_dialog p
    else begin
      External_plugins.set_enabled_persistent ~save_setting
        p.External_plugins.s_id (not enabled);
      (try on_change () with _ -> ());
      close_modal ();
      show ~kernel ~save_setting ~on_change ()
    end
  in
  let make_row (is_gui, name, display_name, version, description, core, enabled) =
    let locked = core in
    let state = if enabled then "● " else "○ " in
    let title =
      state ^ display_name
      ^ (if version = "" then "" else "  v" ^ version)
      ^ (if locked then "  (" ^ Locale.tr "plugin.core" ^ ")" else "")
    in
    let bg = if enabled then c.dc_selected else c.dc_card in
    let hover = if enabled then c.dc_selected else c.dc_input_bg in
    let lbl =
      Label.create ~size:13 ~align:Draw.Min
        ~fg:(Draw.opaque c.dc_text) title
    in
    let action =
      if locked then (fun _ -> ())
      else (fun _ -> toggle is_gui name enabled)
    in
    let btn =
      Widget.button ~kind:Button.Trigger ~label:lbl
        ~bg_off:(Style.opaque_bg bg)
        ~bg_on:(Style.opaque_bg c.dc_selected)
        ~bg_over:(Some (Style.opaque_bg hover))
        ~border_color:(Draw.opaque c.dc_line)
        ~action
        title
    in
    let btn_room = Layout.resident ~w:row_w ~h:30 btn in
    let desc_rooms =
      if description = "" then []
      else
        wrapped_label_rooms ~w:row_w ~size:11 ~line_h:16
          ~fg:c.dc_muted description
    in
    let room =
      Layout.tower ~name:("plugin_row_" ^ name) ~sep:2 ~hmargin:0 ~vmargin:2
        ~align:Draw.Min (btn_room :: desc_rooms)
    in
    Layout.disable_resize room;
    room
  in
  let make_heading text =
    Layout.resident ~w:row_w ~h:22
      (Widget.label ~size:12 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_accent) text)
  in
  let make_external_row (p : External_plugins.plugin_summary) =
    let state = if p.External_plugins.s_enabled then "● " else "○ " in
    let title =
      state ^ p.External_plugins.s_name
      ^ (if p.External_plugins.s_version = "" then ""
         else "  v" ^ p.External_plugins.s_version)
    in
    let bg =
      if p.External_plugins.s_enabled then c.dc_selected else c.dc_card
    in
    let hover =
      if p.External_plugins.s_enabled then c.dc_selected else c.dc_input_bg
    in
    let lbl =
      Label.create ~size:13 ~align:Draw.Min
        ~fg:(Draw.opaque c.dc_text) title
    in
    let action =
      if not p.External_plugins.s_valid then (fun _ -> ())
      else (fun _ -> toggle_external p p.External_plugins.s_enabled)
    in
    let btn =
      Widget.button ~kind:Button.Trigger ~label:lbl
        ~bg_off:(Style.opaque_bg bg)
        ~bg_on:(Style.opaque_bg c.dc_selected)
        ~bg_over:(Some (Style.opaque_bg hover))
        ~border_color:(Draw.opaque c.dc_line)
        ~action
        title
    in
    let btn_room = Layout.resident ~w:row_w ~h:30 btn in
    let desc_lines =
      let parts = ref [] in
      if String.trim p.External_plugins.s_description <> "" then
        parts := !parts @ [p.External_plugins.s_description];
      if String.trim p.External_plugins.s_author <> "" then
        parts := !parts @ ["by " ^ p.External_plugins.s_author];
      if p.External_plugins.s_signed then begin
        let fp =
          match p.External_plugins.s_signer with
          | Some pk -> Plugin_signing.fingerprint pk
          | None -> ""
        in
        parts := !parts @
          [Locale.tr "plugin.signed"
           ^ (if fp = "" then "" else " (" ^ fp ^ ")")]
      end else
        parts := !parts @ [Locale.tr "plugin.unsigned"];
      if p.External_plugins.s_permissions <> [] then begin
        parts := !parts @
          [Locale.tr "plugin.permissions" ^ ": "
           ^ String.concat ", " p.External_plugins.s_permissions];
        if not p.External_plugins.s_consent_ok then
          parts := !parts @ [Locale.tr "plugin.permissions_required"]
      end;
      (match p.External_plugins.s_error with
       | Some e when String.trim e <> "" ->
           parts := !parts @ [e]
       | _ -> ());
      !parts
    in
    let desc_rooms =
      if desc_lines = [] then []
      else
        wrapped_label_rooms ~w:row_w ~size:11 ~line_h:16
          ~fg:c.dc_muted (String.concat "\n" desc_lines)
    in
    let make_small label action =
      let bw = dialog_button_width ~min_w:64 label in
      let btn =
        Widget.button ~kind:Button.Trigger
          ~label:(Label.create ~size:11 ~align:Draw.Center
                    ~fg:(Draw.opaque c.dc_text) label)
          ~bg_off:(Style.opaque_bg c.dc_card)
          ~bg_on:(Style.opaque_bg c.dc_btn_press)
          ~bg_over:(Some (Style.opaque_bg c.dc_hover))
          ~border_color:(Draw.opaque c.dc_line)
          ~action label
      in
      (bw, Layout.resident ~w:bw ~h:24 btn)
    in
    let folder_label = Locale.tr "plugin.open_folder" in
    let log_label = Locale.tr "plugin.view_log" in
    let reload_label = Locale.tr "plugin.reload" in
    let uninstall_label = Locale.tr "plugin.uninstall" in
    let folder_w, folder_room =
      make_small folder_label (fun _ ->
        ignore (App_chrome.open_folder p.External_plugins.s_dir))
    in
    let log_w, log_room =
      make_small log_label (fun _ -> show_log_dialog p)
    in
    let reload_w, reload_room =
      make_small reload_label (fun _ ->
        ignore (External_plugins.reload_plugin p.External_plugins.s_id);
        (try on_change () with _ -> ());
        close_modal ();
        show ~kernel ~save_setting ~on_change ())
    in
    let uninstall_w, uninstall_room =
      make_small uninstall_label (fun _ ->
        if External_plugins.uninstall p.External_plugins.s_id then begin
          (try on_change () with _ -> ());
          close_modal ();
          show ~kernel ~save_setting ~on_change ()
        end)
    in
    let gap = 6 in
    let used = folder_w + log_w + reload_w + uninstall_w + gap * 3 in
    let uninstall_row =
      Layout.flat ~name:("plugin_external_actions_" ^ p.External_plugins.s_id)
        ~sep:gap ~margins:0 [
        folder_room;
        log_room;
        reload_room;
        Layout.empty ~w:(max 0 (row_w - used)) ~h:24 ();
        uninstall_room;
      ]
    in
    Layout.disable_resize uninstall_row;
    let room =
      Layout.tower ~name:("plugin_external_row_" ^ p.External_plugins.s_id)
        ~sep:2 ~hmargin:0 ~vmargin:2 ~align:Draw.Min
        (btn_room :: desc_rooms @ [uninstall_row])
    in
    Layout.disable_resize room;
    room
  in
  let rows =
    match gui_plugins, kernel_plugins, external_plugins with
    | [], [], [] ->
        [ Layout.resident ~w:row_w ~h:24
            (Widget.label ~size:12 ~align:Draw.Min
               ~fg:(Draw.opaque c.dc_muted) "—") ]
    | g, k, ext ->
        let parts = ref [] in
        if g <> [] then begin
          parts := !parts @ [make_heading "GUI"];
          parts := !parts @ List.map make_row g
        end;
        if k <> [] then begin
          parts := !parts @ [make_heading "Kernel"];
          parts := !parts @ List.map make_row k
        end;
        if ext <> [] then begin
          parts := !parts @ [make_heading (Locale.tr "plugin.external")];
          parts := !parts @ List.map make_external_row ext
        end;
        !parts
  in
  let list_content =
    Layout.tower ~name:"plugin_manager_list" ~sep:8 ~hmargin:0 ~vmargin:0
      ~align:Draw.Min rows
  in
  let approx_h =
    List.length rows * 62 + List.length external_plugins * 28 + 12
  in
  let list_room =
    if approx_h > 430 then
      Layout.make_clip ~w:content_w ~h:430 ~scrollbar:true list_content
    else list_content
  in
  Layout.disable_resize list_room;
  let title_room =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "sidebar.plugins"))
  in
  let install_btn =
    let text = Locale.tr "plugin.install" ^ "..." in
    let w = dialog_button_width ~min_w:120 text in
    make_dialog_button ~w ~h:30 ~text ~primary:false
      ~action:(fun () ->
        File_dialog.open_plugin_zip_dialog
          ~theme:(Ui_theme.current_theme_mode ())
          ~initial_dir:(External_plugins.plugin_root ())
          ~on_open:(fun zip_path ->
            let msg =
              match External_plugins.install_zip zip_path with
              | Ok (pid, name) ->
                  (try on_change () with _ -> ());
                  Locale.tr "plugin.install_success" ^ " " ^ name
                  ^ " (" ^ pid ^ ")"
              | Error err ->
                  Locale.tr "plugin.install_error" ^ " " ^ err
            in
            show_info_dialog msg)
          ())
  in
  let market_text = Locale.tr "plugin.market" ^ "..." in
  let market_w = dialog_button_width ~min_w:120 market_text in
  let market_btn =
    make_dialog_button ~w:market_w ~h:30 ~text:market_text ~primary:false
      ~action:(fun () ->
        Plugin_market_dialog.show ~save_setting ~on_change ())
  in
  let close_label = Locale.tr "font.close" in
  let close_w = dialog_button_width ~min_w:96 close_label in
  let install_w = dialog_button_width ~min_w:120 (Locale.tr "plugin.install" ^ "...") in
  let close_btn =
    make_dialog_button ~w:close_w ~h:30 ~text:close_label
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"plugin_manager_footer" ~sep:8 ~margins:0 [
      install_btn;
      market_btn;
      Layout.empty ~w:(max 0 (content_w - install_w - market_w - 16 - close_w)) ~h:30 ();
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"plugin_manager_popup" ~sep:8 ~hmargin:20 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c)
      [ title_room;
        dialog_separator ~w:content_w ~color:c.dc_line;
        list_room;
        footer ]
  in
  show_modal popup
