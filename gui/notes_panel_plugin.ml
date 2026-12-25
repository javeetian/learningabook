(** 内置 GUI 插件：笔记与高亮界面（右侧编辑面板、阅读区右键菜单笔记区、插件页签摘要）。 *)

open Gui_plugin_intf

let name = Gui_plugin_intf.notes_ui_plugin_id
let version = "1.0.0"
let description = "Notes and highlights editing panel"

include Defaults

let name_key = Some "plugin.gui.notes_panel.name"
let description_key = Some "plugin.gui.notes_panel.desc"

let right_sidebar_tabs (_ctx : gui_context) : right_sidebar_tab list =
  [ { rst_id = "notes";
      rst_title = Locale.tr "notes.title";
      rst_build = (fun () -> Notes_panel.build_notes_panel ()) } ]

let selection_menu_sections (_ctx : gui_context)
    (sel : selection_menu_context) : (int * Bogue.Layout.t) list =
  let open Bogue in
  let theme_mode =
    match !Runtime_state.kernel_ref with
    | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
    | None -> `Light
  in
  let (r, g, b) = (Styles.get_theme theme_mode).Styles.sidebar_bg in
  let menu_w = 220 in
  let highlight_label =
    if sel.smc_highlight <> None then Locale.tr "menu.unhighlight"
    else Locale.tr "menu.highlight"
  in
  let note_label =
    if sel.smc_note <> None then Locale.tr "menu.delete_note"
    else Locale.tr "menu.new_note"
  in
  let highlight_btn =
    Widget.button ~kind:Button.Trigger highlight_label
      ~action:(fun _ -> Selection_menu.on_selection_menu_highlight ()) in
  let note_btn =
    Widget.button ~kind:Button.Trigger note_label
      ~action:(fun _ -> Selection_menu.on_selection_menu_note ()) in
  Runtime_state.selection_menu_highlight_btn := Some highlight_btn;
  Runtime_state.selection_menu_note_btn := Some note_btn;
  let swatch color =
    let rgb =
      match Ui_colors.parse_hex_color color with
      | Some c -> c
      | None -> (255, 224, 102)
    in
    let border_line =
      Style.mk_line ~color:(Draw.opaque (110, 110, 110)) ~width:1 ()
    in
    let style =
      Style.create
        ~background:(Style.Solid (Draw.opaque rgb))
        ~border:(Style.mk_border border_line) ()
    in
    let box = Widget.box ~w:22 ~h:22 ~style () in
    Widget.on_click ~click:(fun _ -> Selection_menu.on_selection_menu_color color) box;
    Layout.resident ~w:22 ~h:22 box
  in
  let palette_btn =
    let default_rgb = Annotation_model.custom_highlight_rgb () in
    let (hover, press, border, fg) =
      Selection_menu.palette_button_palette default_rgb
    in
    let label =
      Label.create ~size:12 ~align:Draw.Center ~fg:(Draw.opaque fg) "..."
    in
    let btn =
      Widget.button ~kind:Button.Trigger ~label
        ~bg_off:(Style.opaque_bg default_rgb)
        ~bg_on:(Style.opaque_bg press)
        ~bg_over:(Some (Style.opaque_bg hover))
        ~border_color:(Draw.opaque border)
        ~action:(fun _ -> Selection_menu.on_selection_menu_palette_click ())
        "..."
    in
    Runtime_state.selection_menu_palette_btn := Some btn;
    Layout.resident ~w:22 ~h:22 btn
  in
  let color_row =
    Layout.flat ~sep:4 ~hmargin:4 ~vmargin:2 ~align:Draw.Center
      (List.map swatch Ui_colors.highlight_palette @ [ palette_btn ])
  in
  let style_button key style =
    let text = Locale.tr key in
    let btn =
      Widget.button ~kind:Button.Trigger text
        ~action:(fun _ -> Selection_menu.on_selection_menu_style style)
    in
    Layout.resident ~w:68 ~h:26 btn
  in
  let style_row =
    Layout.flat ~sep:4 ~hmargin:4 ~vmargin:2 ~align:Draw.Center [
      style_button "menu.style_highlight" "highlight";
      style_button "menu.style_underline" "underline";
      style_button "menu.style_strikethrough" "strikethrough";
    ]
  in
  let divider =
    Layout.resident ~w:menu_w ~h:1
      (Widget.box ~w:menu_w ~h:1
         ~style:(Style.of_bg
                   (Style.opaque_bg
                      (Ui_colors.rgb_mix (r, g, b) (255, 255, 255) 0.15)))
         ())
  in
  [ (10, Layout.resident ~w:menu_w ~h:30 highlight_btn);
    (20, Layout.resident ~w:menu_w ~h:30 note_btn);
    (30, divider);
    (40, color_row);
    (50, style_row);
    (60, divider) ]

let utf8_truncate (s : string) (max_chars : int) : string =
  let n = String.length s in
  let pos = ref 0 and count = ref 0 in
  while !pos < n && !count < max_chars do
    let c = Char.code s.[!pos] in
    let len =
      if c < 0x80 then 1
      else if c land 0xE0 = 0xC0 then 2
      else if c land 0xF0 = 0xE0 then 3
      else 4
    in
    pos := min n (!pos + len);
    incr count
  done;
  if !pos >= n then s else String.sub s 0 !pos ^ "..."

let sidebar_widget (ctx : gui_context) : Bogue.Layout.t option =
  let open Bogue in
  match ctx.db, ctx.current_book () with
  | Some db, Some book ->
      let notes =
        try Db.get_notes_for_book db book.Plugin_intf.id with _ -> []
      in
      let notes =
        List.filter (fun (n : Db.note) -> String.trim n.Db.n_content <> "")
          notes
      in
      if notes = [] then None
      else begin
        let (_, fg, accent) =
          match ctx.theme () with
          | `Light -> ((240, 240, 240), (40, 40, 40), (70, 130, 190))
          | `Dark -> ((38, 38, 38), (225, 225, 225), (138, 190, 240))
          | `Paper -> ((243, 232, 208), (80, 60, 40), (150, 90, 40))
          | `Ocean | `Forest | `Custom ->
              ((40, 54, 72), (228, 234, 242), (130, 180, 240))
        in
        let w = 170 in
        let n = List.length notes in
        let title_text =
          try
            Printf.sprintf
              (Scanf.format_from_string (Locale.tr "notes.count") "%d") n
          with _ -> string_of_int n
        in
        let title =
          Layout.resident ~w ~h:20
            (Widget.label ~size:12 ~align:Draw.Min
               ~fg:(Draw.opaque accent) title_text)
        in
        let rows =
          notes
          |> List.filteri (fun i _ -> i < 8)
          |> List.map (fun (n : Db.note) ->
               let text = utf8_truncate (String.trim n.Db.n_content) 22 in
               Layout.resident ~w ~h:20
                 (Widget.label ~size:12 ~align:Draw.Min
                    ~fg:(Draw.opaque fg) text))
        in
        let extra =
          let rest = n - 8 in
          if rest > 0 then
            [ Layout.resident ~w ~h:18
                (Widget.label ~size:11 ~align:Draw.Min
                   ~fg:(Draw.opaque fg) (Printf.sprintf "+%d" rest)) ]
          else []
        in
        Some
          (Layout.tower ~name:"notes_plugin_sidebar" ~sep:4 ~hmargin:0
             ~vmargin:2 ~align:Draw.Min (title :: rows @ extra))
      end
  | _ -> None
