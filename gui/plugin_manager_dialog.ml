(** GUI / Kernel 插件管理弹窗：列出已注册插件的名称、版本、说明与启用状态，
    点击切换启用/禁用并持久化到 settings，同时刷新菜单/工具栏/侧栏。 *)

open Ui_dialogs

let rec show ~(kernel : Kernel.t option) ~(db : Db.t option)
    ~(on_change : unit -> unit) () : unit =
  let open Bogue in
  let c = dialog_colors () in
  let w = 560 in
  let content_w = w - 40 in
  let localize key fallback =
    match key with
    | Some k when Locale.has_key k -> Locale.tr k
    | _ -> fallback
  in
  let gui_plugins =
    Gui_plugin_registry.list_plugins_detailed Gui_plugin_registry.default
    |> List.map (fun (name, version, desc, name_key, desc_key, enabled) ->
         let display_name = localize name_key name in
         let description = localize desc_key desc in
         (true, name, display_name, version, description, enabled))
  in
  let kernel_key name suffix =
    "plugin.kernel." ^ String.lowercase_ascii name ^ "." ^ suffix
  in
  let kernel_plugins =
    match kernel with
    | None -> []
    | Some k ->
        Kernel.list_plugins k
        |> List.map (fun (name, version, desc, enabled) ->
             let name_key =
               Some (kernel_key name "name")
             in
             let desc_key = Some (kernel_key name "desc") in
             let display_name = localize name_key name in
             let description = localize desc_key desc in
             (false, name, display_name, version, description, enabled))
  in
  let toggle is_gui name enabled =
    let next = not enabled in
    if is_gui then
      Gui_plugin_registry.set_enabled Gui_plugin_registry.default name next
    else
      (match kernel with
       | Some k -> Kernel.set_enabled k name next
       | None -> ());
    (match db with
     | Some d ->
         let key =
           (if is_gui then "plugin.gui." else "plugin.kernel.") ^ name
         in
         (try Db.save_setting d key (if next then "1" else "0") with _ -> ())
     | None -> ());
    (try on_change () with _ -> ());
    close_modal ();
    show ~kernel ~db ~on_change ()
  in
  let make_row (is_gui, name, display_name, version, description, enabled) =
    let locked = (not is_gui) && name = "Reader" in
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
    let btn_room = Layout.resident ~w:content_w ~h:30 btn in
    let desc_rooms =
      if description = "" then []
      else
        wrapped_label_rooms ~w:content_w ~size:11 ~line_h:16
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
    Layout.resident ~w:content_w ~h:22
      (Widget.label ~size:12 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_accent) text)
  in
  let rows =
    match gui_plugins, kernel_plugins with
    | [], [] ->
        [ Layout.resident ~w:content_w ~h:24
            (Widget.label ~size:12 ~align:Draw.Min
               ~fg:(Draw.opaque c.dc_muted) "—") ]
    | g, k ->
        let parts = ref [] in
        if g <> [] then begin
          parts := !parts @ [make_heading "GUI"];
          parts := !parts @ List.map make_row g
        end;
        if k <> [] then begin
          parts := !parts @ [make_heading "Kernel"];
          parts := !parts @ List.map make_row k
        end;
        !parts
  in
  let list_room =
    Layout.tower ~name:"plugin_manager_list" ~sep:8 ~hmargin:0 ~vmargin:0
      ~align:Draw.Min rows
  in
  Layout.disable_resize list_room;
  let title_room =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "sidebar.plugins"))
  in
  let close_btn =
    make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "font.close")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"plugin_manager_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(content_w - 96) ~h:30 ();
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
