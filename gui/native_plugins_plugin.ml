(** 原生 OCaml .cmxs 插件 GUI 桥接（隐藏的内部 GUI 插件）：
    将 Native_plugins 中激活的 Plugin_sdk 插件贡献映射到 GUI 贡献点。 *)

open Gui_plugin_intf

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

let make_context (ctx : gui_context) : Plugin_sdk.context =
  let book = ctx.current_book () in
  let sel_text, _ = ctx.current_selection () in
  {
    Plugin_sdk.language = Locale.lang_to_string (ctx.language ());
    theme = theme_to_string (ctx.theme ());
    book_title =
      (match book with Some b -> Some b.Plugin_intf.title | None -> None);
    book_author =
      (match book with Some b -> Some b.Plugin_intf.author | None -> None);
    page = ctx.current_page ();
    total_pages = ctx.total_pages ();
    selection_text = sel_text;
    fixed_layout = ctx.is_fixed_layout ();
    refresh = (fun () -> (try ctx.refresh_ui () with _ -> ()));
    notify = (fun msg -> (try ctx.show_info msg with _ -> ()));
    show_modal = (fun layout -> (try ctx.show_modal layout with _ -> ()));
    close_modal = (fun () -> (try ctx.close_modal () with _ -> ()));
  }

let current_ctx : gui_context option ref = ref None
let loaded_on : (string, unit) Hashtbl.t = Hashtbl.create 4

let maybe_on_load (id : string) (p : Plugin_sdk.plugin) : unit =
  match !current_ctx with
  | None -> ()
  | Some gctx ->
      if not (Hashtbl.mem loaded_on id) then begin
        Hashtbl.replace loaded_on id ();
        match p.Plugin_sdk.on_load with
        | None -> ()
        | Some f ->
            (try f (make_context gctx)
             with exn ->
               Printf.eprintf
                 "[NativePlugins] on_load error (%s): %s\n%!"
                 id (Printexc.to_string exn))
      end

let menu_items (_ctx : gui_context) : menu_item list =
  Native_plugins.active_plugins ()
  |> List.concat_map (fun (plugin_id, plugin) ->
       plugin.Plugin_sdk.menu
       |> List.map (fun (m : Plugin_sdk.menu_item) ->
            {
              mi_id = plugin_id ^ ":" ^ m.Plugin_sdk.mi_id;
              mi_label = Locale.display_current m.Plugin_sdk.mi_label;
              mi_section = section_of_string m.Plugin_sdk.mi_section;
              mi_order = m.Plugin_sdk.mi_order;
              mi_enabled = None;
              mi_action = (fun gctx ->
                m.Plugin_sdk.mi_action (make_context gctx));
            }))

let toolbar_items (_ctx : gui_context) : toolbar_item list =
  Native_plugins.active_plugins ()
  |> List.concat_map (fun (plugin_id, plugin) ->
       plugin.Plugin_sdk.toolbar
       |> List.map (fun (t : Plugin_sdk.toolbar_item) ->
            {
              ti_id = plugin_id ^ ":" ^ t.Plugin_sdk.ti_id;
              ti_label = Locale.display_current t.Plugin_sdk.ti_label;
              ti_order = t.Plugin_sdk.ti_order;
              ti_visible = None;
              ti_active =
                Some (fun gctx ->
                  try t.Plugin_sdk.ti_active (make_context gctx)
                  with _ -> false);
              ti_action = (fun gctx ->
                t.Plugin_sdk.ti_action (make_context gctx));
            }))

let shortcuts (_ctx : gui_context) : shortcut_item list =
  Native_plugins.active_plugins ()
  |> List.concat_map (fun (plugin_id, plugin) ->
       plugin.Plugin_sdk.shortcuts
       |> List.filter_map (fun (s : Plugin_sdk.shortcut_item) ->
            let key = Tsdl.Sdl.get_key_from_name s.Plugin_sdk.si_key in
            if key = Tsdl.Sdl.K.unknown then None
            else
              Some {
                si_id = plugin_id ^ ":" ^ s.Plugin_sdk.si_id;
                si_key = key;
                si_ctrl = s.Plugin_sdk.si_ctrl;
                si_shift = s.Plugin_sdk.si_shift;
                si_visible = None;
                si_enabled = None;
                si_action = (fun gctx ->
                  s.Plugin_sdk.si_action (make_context gctx));
              }))

let selection_menu_items (_ctx : gui_context)
    (_sel : selection_menu_context) : selection_menu_item list =
  Native_plugins.active_plugins ()
  |> List.concat_map (fun (plugin_id, plugin) ->
       plugin.Plugin_sdk.selection
       |> List.map (fun (s : Plugin_sdk.selection_item) ->
            {
              smi_id = plugin_id ^ ":" ^ s.Plugin_sdk.seli_id;
              smi_order = s.Plugin_sdk.seli_order;
              smi_label = (fun _ _ ->
                Locale.display_current s.Plugin_sdk.seli_label);
              smi_visible = None;
              smi_enabled = None;
              smi_action = (fun gctx sel_ctx ->
                let c = make_context gctx in
                let c =
                  { c with
                    Plugin_sdk.selection_text =
                      sel_ctx.Gui_plugin_intf.smc_text }
                in
                s.Plugin_sdk.seli_action c);
            }))

let sidebar_widget (ctx : gui_context) : Bogue.Layout.t option =
  let panels =
    Native_plugins.active_plugins ()
    |> List.filter_map (fun (_, plugin) ->
         match plugin.Plugin_sdk.left_sidebar with
         | None -> None
         | Some panel ->
             let content_w =
               max 80 (max 120 !Left_panel.left_panel_width_ref - 32)
             in
             Some (panel.Plugin_sdk.pn_build (make_context ctx) content_w))
  in
  match panels with
  | [] -> None
  | ps ->
      let open Bogue in
      Some
        (Layout.tower ~name:"native_left_sidebar" ~sep:8 ~margins:0
           ~align:Draw.Min ps)

let right_sidebar_tabs (ctx : gui_context) : right_sidebar_tab list =
  Native_plugins.active_plugins ()
  |> List.concat_map (fun (plugin_id, plugin) ->
       plugin.Plugin_sdk.right_tabs
       |> List.map (fun (panel : Plugin_sdk.panel) ->
            let content_w =
              max 120 (max 120 !Runtime_state.notes_width_ref - 16)
            in
            {
              rst_id = plugin_id ^ ":" ^ panel.Plugin_sdk.pn_id;
              rst_title = Locale.display_current panel.Plugin_sdk.pn_title;
              rst_build =
                (fun () ->
                  panel.Plugin_sdk.pn_build (make_context ctx) content_w);
            }))

let handle_request (_ctx : gui_context) (req : string) : string option =
  if req = "native:list" then begin
    let items =
      Native_plugins.active_plugins ()
      |> List.map (fun (id, p) ->
           `Assoc [
             ("id", `String id);
             ("name", `String p.Plugin_sdk.name);
             ("version", `String p.Plugin_sdk.version);
             ("description", `String p.Plugin_sdk.description);
           ])
    in
    Some (Yojson.Basic.to_string (`List items))
  end else None

let name = "NativeOcamlPlugins"
let version = "1.0.0"
let description = "Native OCaml .cmxs plugin host bridge"
let name_key = None
let description_key = None
let core = true

let on_gui_load (ctx : gui_context) =
  current_ctx := Some ctx;
  Hashtbl.clear loaded_on;
  Native_plugins.plugin_activated_ref := (fun id p -> maybe_on_load id p);
  Native_plugins.plugin_deactivated_ref :=
    (fun id _ -> Hashtbl.remove loaded_on id);
  List.iter (fun (id, p) -> maybe_on_load id p)
    (Native_plugins.active_plugins ())

let on_gui_unload () =
  current_ctx := None;
  Native_plugins.plugin_activated_ref := (fun _ _ -> ());
  Native_plugins.plugin_deactivated_ref := (fun _ _ -> ());
  Hashtbl.clear loaded_on
