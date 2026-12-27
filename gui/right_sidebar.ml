(** 右侧栏宿主：支持多个插件贡献右侧栏页签。
    只存在一个提供者时直接显示其布局；多个提供者时顶部显示页签栏。 *)

open Runtime_state

let active_id : string option ref = ref None

(** 解析当前已启用插件提供的右侧栏页签 *)
let resolve_tabs () =
  try
    Gui_plugin_registry.resolved_right_sidebar_tabs
      Gui_plugin_registry.default
  with _ -> []

let build_provider (tab : Gui_plugin_registry.resolved_right_sidebar_tab) =
  try tab.Gui_plugin_registry.rrst_build () with exn ->
    Printf.eprintf "[RightSidebar] provider '%s' failed: %s\n%!"
      tab.Gui_plugin_registry.rrst_id (Printexc.to_string exn);
    Bogue.Layout.empty ~w:(max 120 !notes_width_ref)
      ~h:(max 240 !notes_panel_height) ()

let rec build_panel () : Bogue.Layout.t option =
  match resolve_tabs () with
  | [] -> None
  | [ tab ] -> Some (build_provider tab)
  | tabs ->
      let open Bogue in
      let current =
        match !active_id with
        | Some id
          when List.exists (fun (t : Gui_plugin_registry.resolved_right_sidebar_tab) ->
                   t.Gui_plugin_registry.rrst_id = id) tabs ->
            id
        | _ ->
            let id =
              (List.hd tabs).Gui_plugin_registry.rrst_id
            in
            active_id := Some id;
            id
      in
      let theme_mode =
        match !kernel_ref with
        | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
        | None -> `Light
      in
      let theme = Styles.get_theme theme_mode in
      let bg = theme.Styles.sidebar_bg in
      let text_rgb = theme.Styles.text_color in
      let accent = theme.Styles.accent_color in
      let muted =
        match theme_mode with
        | `Dark -> (160, 160, 160)
        | `Paper -> (120, 105, 85)
        | `Ocean | `Forest | `Custom ->
            Ui_colors.rgb_mix text_rgb bg 0.45
        | `Light -> (120, 120, 120)
      in
      let w = max 160 !notes_width_ref in
      let n = max 1 (List.length tabs) in
      let tab_w = max 50 ((w - 8 - 4 * (n - 1)) / n) in
      let make_tab (tab : Gui_plugin_registry.resolved_right_sidebar_tab) =
        let active = tab.Gui_plugin_registry.rrst_id = current in
        let fg = if active then accent else muted in
        let lbl =
          Widget.label ~size:12 ~fg:(Draw.opaque fg)
            tab.Gui_plugin_registry.rrst_title
        in
        let btn =
          Widget.button ~kind:Button.Trigger
            ~label:(Widget.get_label lbl)
            ~bg_on:(Style.color_bg Draw.none)
            ~bg_off:(Style.color_bg Draw.none)
            ~bg_over:None
            ~action:(fun _ ->
              active_id := Some tab.Gui_plugin_registry.rrst_id;
              refresh ())
            ""
        in
        Layout.resident
          ~name:("right_tab_" ^ tab.Gui_plugin_registry.rrst_id)
          ~w:tab_w ~h:24 btn
      in
      let tab_bar =
        Layout.flat ~name:"right_sidebar_tabs" ~sep:4 ~hmargin:4 ~vmargin:3
          ~background:(Layout.opaque_bg bg)
          (List.map make_tab tabs)
      in
      Layout.disable_resize tab_bar;
      let active_tab =
        List.find
          (fun (t : Gui_plugin_registry.resolved_right_sidebar_tab) ->
            t.Gui_plugin_registry.rrst_id = current)
          tabs
      in
      let content = build_provider active_tab in
      let panel =
        Layout.tower ~name:"right_sidebar_tabs_panel" ~sep:0 ~margins:0
          ~resize:Layout.Resize.Disable
          ~background:(Layout.opaque_bg bg)
          [ tab_bar; content ]
      in
      Layout.disable_resize panel;
      Some panel

(** 初始构建：由 Layout_builder 调用，记录 notes_room *)
and build () : Bogue.Layout.t option =
  let panel = build_panel () in
  notes_room := panel;
  panel

(** 重建并替换当前右侧栏房间（页签切换、笔记刷新、插件启停时调用） *)
and refresh () : unit =
  match !notes_room with
  | None -> ()
  | Some old_panel ->
      let new_panel =
        match build_panel () with
        | Some p -> p
        | None ->
            Bogue.Layout.empty ~w:(max 120 !notes_width_ref)
              ~h:(max 240 !notes_panel_height) ()
      in
      let _ = Bogue.Layout.replace_room ~by:new_panel old_panel in
      notes_room := Some new_panel;
      (try !relayout_ref () with _ -> ())

(** 供课堂模式等外部模块切换当前右侧栏页签（按完整 id，如 "Classroom:classroom"） *)
let select_tab (id : string) : unit =
  if !active_id <> Some id then begin
    active_id := Some id;
    refresh ()
  end

let current_tab_id () : string option = !active_id

let () = select_right_tab_ref := select_tab
