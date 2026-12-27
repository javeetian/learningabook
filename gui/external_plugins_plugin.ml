(** 外部插件 GUI 桥接（隐藏的内部 GUI 插件）：
    把 External_plugins 中运行中的进程外插件贡献转换为现有 GUI 贡献点
    （菜单 / 工具栏 / 快捷键 / 右键菜单项），并执行插件返回的声明式指令。 *)

open Gui_plugin_intf
open Ui_dialogs
open External_plugins

include Gui_plugin_intf.Defaults

let theme_to_string (t : theme_mode) : string =
  match t with
  | `Light -> "light"
  | `Dark -> "dark"
  | `Paper -> "paper"
  | `Ocean -> "ocean"
  | `Forest -> "forest"
  | `Custom -> "custom"

let section_of_string (s : string) : menu_section =
  match String.lowercase_ascii (String.trim s) with
  | "tools" | "tool" -> Menu_tools
  | "file" -> Menu_file
  | "view" -> Menu_view
  | "settings" -> Menu_settings
  | "help" -> Menu_help
  | _ -> Menu_plugins

let book_json (ctx : gui_context) : Yojson.Basic.t =
  match ctx.current_book () with
  | None -> `Null
  | Some b ->
      `Assoc [
        ("id", `String b.Plugin_intf.id);
        ("title", `String b.Plugin_intf.title);
        ("author", `String b.Plugin_intf.author);
        ("file_path", `String b.Plugin_intf.file_path);
        ("total_pages", `Int b.Plugin_intf.total_pages);
      ]

let make_context (ctx : gui_context) : Yojson.Basic.t =
  let text, range = ctx.current_selection () in
  let sel =
    `Assoc [
      ("text", `String text);
      ("range", match range with
        | Some (s, e) -> `List [`Int s; `Int e]
        | None -> `Null);
    ]
  in
  `Assoc [
    ("book", book_json ctx);
    ("page", `Int (ctx.current_page ()));
    ("total_pages", `Int (ctx.total_pages ()));
    ("fixed_layout", `Bool (ctx.is_fixed_layout ()));
    ("selection", sel);
  ]

let selection_context_json (ctx : gui_context) (sel : selection_menu_context) :
    Yojson.Basic.t =
  let highlight =
    match sel.smc_highlight with
    | Some h ->
        `Assoc [
          ("id", `Int h.Db.h_id);
          ("color", `String h.Db.h_color);
          ("style", `String h.Db.h_style);
        ]
    | None -> `Null
  in
  let note =
    match sel.smc_note with
    | Some n ->
        `Assoc [
          ("id", `Int n.Db.n_id);
          ("content", `String n.Db.n_content);
        ]
    | None -> `Null
  in
  let ch, s, e = sel.smc_range in
  `Assoc [
    ("book", book_json ctx);
    ("page", `Int (ctx.current_page ()));
    ("total_pages", `Int (ctx.total_pages ()));
    ("fixed_layout", `Bool (ctx.is_fixed_layout ()));
    ("selection", `Assoc [
       ("text", `String sel.smc_text);
       ("range", `List [`Int ch; `Int s; `Int e]);
       ("highlight", highlight);
       ("note", note);
     ]);
  ]

let json_string_field k fields default =
  match List.assoc_opt k fields with
  | Some (`String s) -> s
  | _ -> default

let json_bool_field k fields default =
  match List.assoc_opt k fields with
  | Some (`Bool b) -> b
  | _ -> default

let json_list_field k fields =
  match List.assoc_opt k fields with
  | Some (`List xs) -> xs
  | _ -> []

let invoke_action (ctx : gui_context) (plugin_id : string) (id : string) =
  External_plugins.invoke plugin_id id (make_context ctx)

let resolve_text (plugin_id : string) (key : string option) (fallback : string) :
    string =
  match key with
  | Some k when String.trim k <> "" ->
      External_plugins.plugin_tr plugin_id (String.trim k) fallback
  | _ -> Locale.display_current fallback

let resolved_field (plugin_id : string) fields key key_field default =
  let key_val = json_string_field key_field fields "" in
  let fallback = json_string_field key fields default in
  if String.trim key_val <> "" then
    External_plugins.plugin_tr plugin_id (String.trim key_val) fallback
  else Locale.display_current fallback

let panel_colors (ctx : gui_context) =
  let theme = Styles.get_theme (ctx.theme ()) in
  let bg = theme.Styles.sidebar_bg in
  let fg = theme.Styles.text_color in
  let accent = theme.Styles.accent_color in
  let muted = Ui_colors.rgb_mix fg bg 0.55 in
  (bg, fg, accent, muted)

let build_panel_layout (ctx : gui_context) (plugin_id : string)
    (panel : panel) ~(width : int) : Bogue.Layout.t =
  let open Bogue in
  let bg, fg, accent, _muted = panel_colors ctx in
  let content_w = max 80 (width - 16) in
  let btn_bg = Ui_colors.rgb_mix accent bg 0.16 in
  let btn_hover = Ui_colors.rgb_mix accent bg 0.28 in
  let btn_press = Ui_colors.rgb_mix accent bg 0.38 in
  let btn_line = Ui_colors.rgb_mix accent bg 0.45 in
  let title_text =
    resolve_text plugin_id panel.pn_title_key panel.pn_title
  in
  let title_rooms =
    if String.trim title_text = "" then []
    else
      wrapped_label_rooms ~w:content_w ~size:13 ~line_h:20
        ~fg:accent title_text
  in
  let item_rooms =
    List.concat_map (fun (item : panel_item) ->
      match String.lowercase_ascii item.pi_kind with
      | "heading" ->
          let text =
            resolve_text plugin_id item.pi_text_key item.pi_text
          in
          if String.trim text = "" then []
          else
            wrapped_label_rooms ~w:content_w ~size:13 ~line_h:20
              ~fg:accent text
      | "kv" ->
          let label =
            resolve_text plugin_id item.pi_label_key item.pi_label
          in
          let value =
            resolve_text plugin_id item.pi_value_key item.pi_value
          in
          let text =
            if label = "" then value
            else if value = "" then label
            else label ^ ": " ^ value
          in
          if String.trim text = "" then []
          else
            wrapped_label_rooms ~w:content_w ~size:12 ~line_h:18
              ~fg:fg text
      | "button" ->
          let label =
            resolve_text plugin_id item.pi_label_key item.pi_label
          in
          if String.trim label = "" || item.pi_action = "" then []
          else
            let lbl =
              Label.create ~size:12 ~align:Draw.Center
                ~fg:(Draw.opaque accent) label
            in
            let tw, _ = Label.size lbl in
            let bw = min content_w (max 76 (tw + 24)) in
            let btn =
              Widget.button ~kind:Button.Trigger ~label:lbl
                ~bg_on:(Style.opaque_bg btn_press)
                ~bg_off:(Style.opaque_bg btn_bg)
                ~bg_over:(Some (Style.opaque_bg btn_hover))
                ~border_color:(Draw.opaque btn_line)
                ~action:(fun _ ->
                  invoke_action ctx plugin_id item.pi_action)
                label
            in
            [Layout.resident ~w:bw ~h:26 btn]
      | _ ->
          let text =
            resolve_text plugin_id item.pi_text_key item.pi_text
          in
          if String.trim text = "" then []
          else
            wrapped_label_rooms ~w:content_w ~size:12 ~line_h:18
              ~fg:fg text
    ) panel.pn_items
  in
  let rooms = title_rooms @ item_rooms in
  let rooms =
    if rooms = [] then [Layout.empty ~w:content_w ~h:1 ()] else rooms
  in
  Layout.tower ~name:("external_panel_" ^ plugin_id ^ "_" ^ panel.pn_id)
    ~sep:4 ~hmargin:8 ~vmargin:8 ~align:Draw.Min
    ~background:(Layout.opaque_bg bg) rooms

let show_external_dialog (plugin_id : string)
    (fields : (string * Yojson.Basic.t) list) : unit =
  let open Bogue in
  let c = dialog_colors () in
  let plugin_name = External_plugins.display_name_of plugin_id in
  let title_text =
    resolved_field plugin_id fields "title" "title_key" plugin_name
  in
  let message =
    resolved_field plugin_id fields "message" "message_key" ""
  in
  let dialog_id = json_string_field "id" fields "" in
  let content_w = 440 in
  let label_w = content_w - 24 in
  let title =
    Layout.resident ~w:label_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) title_text)
  in
  let message_rooms =
    if String.trim message = "" then []
    else
      wrapped_label_rooms ~w:label_w ~size:13 ~line_h:20
        ~fg:c.dc_text message
  in
  let input_spec =
    match List.assoc_opt "input" fields with
    | Some (`Assoc f) -> Some f
    | _ -> None
  in
  let input_ref : Input_field.t option ref = ref None in
  let input_rooms =
    match input_spec with
    | None -> []
    | Some f ->
        let label =
          resolved_field plugin_id f "label" "label_key" ""
        in
        let placeholder = json_string_field "placeholder" f "" in
        let value = json_string_field "value" f "" in
        let max_chars =
          match List.assoc_opt "max_chars" f with
          | Some (`Int i) -> max 1 (min 500 i)
          | _ -> 200
        in
        let label_rooms =
          if String.trim label = "" then []
          else
            wrapped_label_rooms ~w:label_w ~size:12 ~line_h:18
              ~fg:c.dc_text label
        in
        let inp =
          Input_field.create ~font_size:13 ~width:label_w ~height:30
            ~prompt:placeholder
            ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text
            ~prompt_rgb:c.dc_muted ~border_rgb:c.dc_input_border
            ~max_chars value
        in
        input_ref := Some inp;
        let layout_room =
          match Input_field.layout inp with
          | Some r -> r
          | None -> Layout.empty ~w:label_w ~h:30 ()
        in
        label_rooms @ [layout_room]
  in
  let raw_buttons =
    json_list_field "buttons" fields
    |> List.filter_map (function
         | `Assoc f ->
             let id = json_string_field "id" f "" in
             let label =
               resolved_field plugin_id f "label" "label_key" id
             in
             if id = "" || label = "" then None
             else
               Some (id, label, json_bool_field "primary" f false)
         | _ -> None)
  in
  let buttons =
    if raw_buttons = [] then
      [ ("__close__", Locale.tr "font.close", true) ]
    else raw_buttons
  in
  let built =
    List.map (fun (id, label, primary) ->
      let bw = dialog_button_width ~min_w:96 label in
      let btn =
        make_dialog_button ~w:bw ~h:30 ~text:label ~primary
          ~action:(fun () ->
            let input_value =
              match !input_ref with
              | Some inp -> Input_field.get_text inp
              | None -> ""
            in
            close_modal ();
            let event_fields = [
              ("plugin_id", `String plugin_id);
              ("dialog_id", `String dialog_id);
              ("button_id", `String id);
            ] in
            let event_fields =
              match input_spec with
              | Some _ -> event_fields @ [("input_value", `String input_value)]
              | None -> event_fields
            in
            External_plugins.send_event "dialog_button" event_fields)
      in
      let actual_w, _ = Layout.get_size btn in
      (actual_w, btn)) buttons
  in
  let buttons_w =
    List.fold_left (fun acc (w, _) -> acc + w + 8) 0 built
  in
  let button_rooms = List.map snd built in
  let footer =
    Layout.flat ~name:"external_plugin_dialog_footer" ~sep:8 ~margins:0
      (Layout.empty ~w:(max 0 (content_w - buttons_w + 8)) ~h:30 ()
       :: button_rooms)
  in
  let body_rooms =
    [title]
    @ (if message_rooms = [] && input_rooms = [] then []
       else dialog_separator ~w:label_w ~color:c.dc_line :: message_rooms)
    @ input_rooms
    @ [footer]
  in
  let popup =
    Layout.tower ~name:"external_plugin_dialog" ~sep:10 ~hmargin:20 ~vmargin:16
      ~align:Draw.Min ~background:(dialog_card_background c) body_rooms
  in
  show_modal popup;
  (match !input_ref with
   | Some inp ->
       Sync.push (fun () -> (try Input_field.focus inp with _ -> ()))
   | None -> ())

let poll_timer_ref : Bogue.Timeout.t option ref = ref None
let poll_active_ref : bool ref = ref false

let rec poll_tick () =
  poll_timer_ref := None;
  (try External_plugins.poll_once () with _ -> ());
  if !poll_active_ref then
    poll_timer_ref := Some (Bogue.Timeout.add 60 poll_tick)

let start_polling () =
  poll_active_ref := true;
  match !poll_timer_ref with
  | Some _ -> ()
  | None -> poll_tick ()

let stop_polling () =
  poll_active_ref := false;
  (match !poll_timer_ref with
   | Some t -> (try Bogue.Timeout.cancel t with _ -> ()); poll_timer_ref := None
   | None -> ())

let handle_commands (ctx : gui_context) (plugin_id : string)
    (commands : Yojson.Basic.t list) : unit =
  List.iter (fun cmd ->
    match cmd with
    | `Assoc fields ->
        (match List.assoc_opt "cmd" fields with
         | Some (`String "notify") ->
             let msg =
               resolved_field plugin_id fields "message" "message_key" ""
             in
             if String.trim msg <> "" then
               show_info_dialog msg
         | Some (`String "show_dialog") ->
             show_external_dialog plugin_id fields
         | Some (`String "refresh") ->
             (try ctx.refresh_ui () with _ -> ())
         | _ -> ())
    | _ -> ()) commands

let name = "ExternalPlugins"
let version = "1.0.0"
let description = "External plugin host bridge"
let name_key = None
let description_key = None
let core = true

let on_gui_load (ctx : gui_context) =
  External_plugins.set_host_state
    ~language:(Locale.lang_to_string (ctx.language ()))
    ~theme:(theme_to_string (ctx.theme ()));
  External_plugins.refresh_ui_ref := (fun () ->
    try ctx.refresh_ui () with _ -> ());
  External_plugins.execute_commands_ref := (fun plugin_id cmds ->
    handle_commands ctx plugin_id cmds);
  External_plugins.start_enabled_plugins ();
  start_polling ()

let on_gui_unload () =
  stop_polling ();
  External_plugins.shutdown ();
  External_plugins.refresh_ui_ref := (fun () -> ());
  External_plugins.execute_commands_ref := (fun _ _ -> ())

let on_book_open (ctx : gui_context) (book : Plugin_intf.book_handle) =
  ignore ctx;
  External_plugins.dispatch_book_open
    ~id:book.Plugin_intf.id
    ~title:book.Plugin_intf.title
    ~author:book.Plugin_intf.author
    ~file_path:book.Plugin_intf.file_path
    ~total_pages:book.Plugin_intf.total_pages

let on_book_close (_ctx : gui_context) =
  External_plugins.dispatch_book_close ()

let on_page_change (ctx : gui_context) (page : int) =
  External_plugins.dispatch_page_change
    ~page ~total_pages:(ctx.total_pages ())

let on_theme_change (_ctx : gui_context) (theme : theme_mode) =
  External_plugins.dispatch_theme_change ~theme:(theme_to_string theme)

let on_language_change (_ctx : gui_context) (lang : Locale.lang) =
  External_plugins.dispatch_language_change
    ~language:(Locale.lang_to_string lang)

let on_selection (_ctx : gui_context) (text : string) (_range : (int * int) option) =
  External_plugins.dispatch_selection_change ~text ~range:None

let menu_items (_ctx : gui_context) : menu_item list =
  External_plugins.active_contributions ()
  |> List.concat_map (fun (plugin_id, contribs) ->
       contribs.menu
       |> List.map (fun (mc : menu_contribution) ->
            {
              mi_id = plugin_id ^ ":" ^ mc.mc_id;
              mi_label = resolve_text plugin_id mc.mc_label_key mc.mc_label;
              mi_section = section_of_string mc.mc_section;
              mi_order = mc.mc_order;
              mi_enabled = None;
              mi_action = (fun ctx ->
                invoke_action ctx plugin_id mc.mc_id);
            }))

let toolbar_items (_ctx : gui_context) : toolbar_item list =
  External_plugins.active_contributions ()
  |> List.concat_map (fun (plugin_id, contribs) ->
       contribs.toolbar
       |> List.map (fun (tc : toolbar_contribution) ->
            {
              ti_id = plugin_id ^ ":" ^ tc.tc_id;
              ti_label = resolve_text plugin_id tc.tc_label_key tc.tc_label;
              ti_order = tc.tc_order;
              ti_visible = None;
              ti_active = Some (fun _ -> tc.tc_active);
              ti_action = (fun ctx ->
                invoke_action ctx plugin_id tc.tc_id);
            }))

let shortcuts (_ctx : gui_context) : shortcut_item list =
  External_plugins.active_contributions ()
  |> List.concat_map (fun (plugin_id, contribs) ->
       contribs.shortcuts
       |> List.filter_map (fun (sc : shortcut_contribution) ->
            let key = Tsdl.Sdl.get_key_from_name sc.sc_key in
            if key = Tsdl.Sdl.K.unknown then None
            else
              Some {
                si_id = plugin_id ^ ":" ^ sc.sc_id;
                si_key = key;
                si_ctrl = sc.sc_ctrl;
                si_shift = sc.sc_shift;
                si_visible = None;
                si_enabled = None;
                si_action = (fun ctx ->
                  invoke_action ctx plugin_id sc.sc_id);
              }))

let selection_menu_items (_ctx : gui_context)
    (_sel : selection_menu_context) : selection_menu_item list =
  External_plugins.active_contributions ()
  |> List.concat_map (fun (plugin_id, contribs) ->
       contribs.selection
       |> List.map (fun (sc : selection_contribution) ->
            {
              smi_id = plugin_id ^ ":" ^ sc.selc_id;
              smi_order = sc.selc_order;
              smi_label = (fun _ _ ->
                resolve_text plugin_id sc.selc_label_key sc.selc_label);
              smi_visible = None;
              smi_enabled = None;
              smi_action = (fun ctx sel_ctx ->
                External_plugins.invoke plugin_id sc.selc_id
                  (selection_context_json ctx sel_ctx));
            }))

let sidebar_widget (ctx : gui_context) : Bogue.Layout.t option =
  let panels =
    External_plugins.active_contributions ()
    |> List.filter_map (fun (plugin_id, contribs) ->
         match contribs.left_sidebar with
         | None -> None
         | Some panel ->
             let w =
               max 80 (max 120 !Left_panel.left_panel_width_ref - 16)
             in
             Some (build_panel_layout ctx plugin_id panel ~width:w))
  in
  match panels with
  | [] -> None
  | ps ->
      let open Bogue in
      Some
        (Layout.tower ~name:"external_left_sidebar" ~sep:8 ~margins:0
           ~align:Draw.Min ps)

let right_sidebar_tabs (ctx : gui_context) : right_sidebar_tab list =
  External_plugins.active_contributions ()
  |> List.concat_map (fun (plugin_id, contribs) ->
       contribs.right_tabs
       |> List.map (fun (panel : panel) ->
            {
              rst_id = panel.pn_id;
              rst_title =
                resolve_text plugin_id panel.pn_title_key panel.pn_title;
              rst_build = (fun () ->
                build_panel_layout ctx plugin_id panel
                  ~width:(max 120 !Runtime_state.notes_width_ref));
            }))

let handle_request (_ctx : gui_context) (req : string) : string option =
  if req = "external:list" then begin
    let items =
      External_plugins.list_plugins ()
      |> List.map (fun (p : plugin_summary) ->
           `Assoc [
             ("id", `String p.s_id);
             ("name", `String p.s_name);
             ("version", `String p.s_version);
             ("enabled", `Bool p.s_enabled);
             ("running", `Bool p.s_running);
             ("error", match p.s_error with
               | Some e -> `String e | None -> `Null);
           ])
    in
    Some (Yojson.Basic.to_string (`List items))
  end else None
