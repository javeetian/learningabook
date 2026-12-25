(** 在线翻译 GUI：目标语言/服务配置状态、语言选择面板、翻译设置/结果/历史弹窗与异步请求入口。 *)

open Runtime_state
open Ui_dialogs
open Ui_colors
open Ui_fallback_text

(* 由主窗口在相关状态/回调定义后注入宿主回调，避免 UI 模块反向依赖 Main_window *)
type host = {
  current_book_id : unit -> string;
  current_page_1 : unit -> int;
  selected_text : int -> int -> int -> string;
  find_note_for_range : highlight_id:int option -> int -> int -> int -> Db.note option;
  find_highlight_for_range : int -> int -> int -> Db.highlight option;
  refresh_page_notes : unit -> unit;
  render_underlines_only : unit -> unit;
}

let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let get_host () =
  match !host_ref with
  | Some h -> h
  | None -> failwith "translate host not initialized"
let cur_book_id () = try (get_host ()).current_book_id () with _ -> ""
let cur_page_1 () = try (get_host ()).current_page_1 () with _ -> 1
let host_selected_text ch s e = try (get_host ()).selected_text ch s e with _ -> ""
let host_find_note_for_range ?highlight_id ch s e =
  try (get_host ()).find_note_for_range ~highlight_id ch s e with _ -> None
let host_find_highlight_for_range ch s e =
  try (get_host ()).find_highlight_for_range ch s e with _ -> None
let host_refresh_page_notes () = try (get_host ()).refresh_page_notes () with _ -> ()
let host_render_underlines_only () = try (get_host ()).render_underlines_only () with _ -> ()

(* 在线翻译：目标语言设置（auto/zh-CN/en/...）、服务配置与右键菜单触发回调 *)
let translate_target_ref : string ref = ref "auto"
(* 自定义/更多语言按钮记住的语言；单击选中它，双击打开语言选择面板 *)
let translate_custom_target_ref : string ref = ref "auto"
(* 翻译结果弹窗的在位重新翻译状态：active 表示结果弹窗当前可见；切换弹窗/打开语言面板时
   switching 为 true，避免关闭旧弹窗时误取消进行中的请求；结果在弹窗被临时遮盖时暂存 *)
let translate_result_active_ref = ref false
let translate_result_switching_ref = ref false
let translate_result_stash_ref :
    (int * string * Translate.translation) option ref = ref None
let translate_provider_ref : string ref = ref "google"
let translate_deepl_key_ref : string ref = ref ""
let translate_openai_key_ref : string ref = ref ""
let translate_openai_base_ref : string ref =
  ref Translate.default_config.base_url
let translate_openai_model_ref : string ref =
  ref Translate.default_config.model
let current_translate_config () : Translate.provider_config =
  let provider = Translate.normalize_provider !translate_provider_ref in
  let api_key =
    match provider with
    | "deepl" -> !translate_deepl_key_ref
    | "openai" -> !translate_openai_key_ref
    | _ -> ""
  in
  { Translate.provider = provider;
    api_key = api_key;
    base_url = !translate_openai_base_ref;
    model = !translate_openai_model_ref }
let start_translation_ref : (int * int * int -> unit) ref = ref (fun _ -> ())
let translate_request_gen = ref 0

let translate_language_label (code : string) : string =
  Translate.language_label code

let translate_preset_targets =
  ["auto"; "zh-CN"; "zh-TW"; "en"; "ja"; "ko"; "fr"; "de"; "es"; "ru"]

let translate_target_options () : (string * string) list =
  List.map (fun code -> (code, translate_language_label code))
    translate_preset_targets

(** 结果弹窗单行目标语言按钮的短标签 *)
let translate_target_short_label (code : string) : string =
  match code with
  | "auto" -> Locale.tr "translate.target_short_auto"
  | "zh-CN" -> Locale.tr "translate.target_short_zh_cn"
  | "zh-TW" -> Locale.tr "translate.target_short_zh_tw"
  | "en" -> "EN"
  | "ja" -> "JA"
  | "ko" -> "KO"
  | "fr" -> "FR"
  | "de" -> "DE"
  | "es" -> "ES"
  | "ru" -> "RU"
  | other -> other

let translate_trim (s : string) : string = String.trim s

let translate_config_error_localized (cfg : Translate.provider_config) : string option =
  match Translate.config_error cfg with
  | None -> None
  | Some err ->
      Some
        (match err with
         | "DeepL API key is not configured" ->
             Locale.tr "translate.error_deepl_key"
         | "OpenAI API key is not configured" ->
             Locale.tr "translate.error_openai_key"
         | "OpenAI-compatible base URL is not configured"
         | "OpenAI-compatible base URL must start with http:// or https://" ->
             Locale.tr "translate.error_openai_base"
         | "OpenAI-compatible model is not configured" ->
             Locale.tr "translate.error_openai_model"
         | other -> other)

type translate_dialog_draft = {
  td_provider : string;
  td_deepl_key : string;
  td_openai_key : string;
  td_openai_base : string;
  td_openai_model : string;
}

(** 目标语言选择面板（类似高亮色盘逻辑）：网格选择常用/内置语言，或输入自定义语言代码，
    点击「应用」生效；取消、Esc 或点击弹窗外不生效。 *)
let show_translate_language_palette ~(current : string) ~(title : string)
    ~(hint : string) ~(on_cancel : unit -> unit)
    ~(on_pick : string -> unit) : unit =
  let open Bogue in
  let c = dialog_colors () in
  let w = 560 in
  let content_w = w - 40 in
  let palette_codes =
    "auto" :: List.map (fun (l : Translate.language_option) -> l.Translate.lo_code)
      Translate.language_registry
  in
  let cols = 4 in
  let gap = 3 in
  let cell_h = 24 in
  let cell_w = (content_w - (cols - 1) * gap) / cols in
  let code_array = Array.of_list palette_codes in
  let total = Array.length code_array in
  let rows = (total + cols - 1) / cols in
  let grid_h = rows * cell_h + max 0 (rows - 1) * gap in
  let resolved = ref false in
  let selected_idx = ref None in
  let find_idx code =
    let norm =
      match Translate.normalize_target_code_input code with
      | Some x -> x
      | None -> code
    in
    let rec loop i =
      if i >= total then None
      else if code_array.(i) = norm then Some i
      else loop (i + 1)
    in
    loop 0
  in
  selected_idx := find_idx current;
  let update_grid_selection : (unit -> unit) ref = ref (fun () -> ()) in
  let finish code =
    resolved := true;
    Input_field.clear_active ();
    close_modal ();
    on_pick code
  in
  let error_label =
    Widget.label ~size:12 ~align:Draw.Min
      ~fg:(Draw.opaque (if rgb_is_dark c.dc_card then (255, 140, 130)
                         else (190, 60, 50))) ""
  in
  let clear_error () =
    Widget.set_text error_label "";
    Widget.update error_label
  in
  let preview_label =
    Widget.label ~size:12 ~align:Draw.Min ~fg:(Draw.opaque c.dc_accent) ""
  in
  let set_preview code =
    let text =
      match Translate.normalize_target_code_input code with
      | Some norm ->
          Locale.tr "translate.palette_current"
          ^ translate_language_label norm ^ " (" ^ norm ^ ")"
      | None -> Locale.tr "translate.palette_current" ^ code
    in
    Widget.set_text preview_label text;
    Widget.update preview_label
  in
  let input_ref : Input_field.t option ref = ref None in
  let submit () =
    match !input_ref with
    | None -> ()
    | Some inp ->
        (match Translate.normalize_target_code_input
                 (Input_field.get_text inp) with
         | Some code ->
             clear_error ();
             finish code
         | None ->
             Widget.set_text error_label
               (Locale.tr "translate.palette_error");
             Widget.update error_label)
  in
  let initial_input =
    match !selected_idx with
    | Some i -> code_array.(i)
    | None -> current
  in
  set_preview initial_input;
  let input_label_w = 100 in
  let input_w = content_w - input_label_w - 8 in
  let input =
    Input_field.create ~font_size:13 ~width:input_w ~height:30
      ~prompt:(Locale.tr "translate.palette_prompt") ~max_chars:24
      ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text ~prompt_rgb:c.dc_muted
      ~border_rgb:c.dc_input_border
      ~on_change:(fun i ->
        match Translate.normalize_target_code_input
                (Input_field.get_text i) with
        | Some code ->
            clear_error ();
            set_preview code;
            selected_idx := find_idx code;
            !update_grid_selection ()
        | None -> ())
      initial_input
  in
  input_ref := Some input;
  let input_widget = Input_field.widget input in
  Widget.add_connection input_widget
    (Widget.connect_main input_widget input_widget
       (fun _ _ ev ->
         if Trigger.event_kind ev = `Key_down then begin
           let key = Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.keyboard_keycode in
           if key = Tsdl.Sdl.K.return || key = Tsdl.Sdl.K.kp_enter then submit ()
         end)
       [Trigger.key_down]);
  let input_room =
    match Input_field.layout input with
    | Some r -> r
    | None -> Layout.empty ~w:input_w ~h:30 ()
  in
  let input_label =
    Layout.resident ~w:input_label_w ~h:30
      (Widget.label ~size:12 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "translate.palette_custom"))
  in
  let custom_row =
    Layout.flat ~name:"translate_palette_custom_row" ~sep:8 ~margins:0 [
      input_label; input_room;
    ]
  in
  let grid_widget =
    Widget.sdl_area ~w:content_w ~h:grid_h
      ~style:(Style.of_bg (Style.opaque_bg c.dc_card)) ()
  in
  let grid_area = Widget.get_sdl_area grid_widget in
  update_grid_selection := (fun () -> Sdl_area.update grid_area);
  let grid_room = Layout.resident ~w:content_w ~h:grid_h grid_widget in
  Sdl_area.clear grid_area;
  Sdl_area.add grid_area ~name:"translate_language_palette" (fun renderer ->
      Array.iteri (fun i code ->
          let col = i mod cols and row = i / cols in
          let x = col * (cell_w + gap) and y = row * (cell_h + gap) in
          let selected = !selected_idx = Some i in
          let (fr, fg, fb) =
            if selected then c.dc_selected else c.dc_card
          in
          let rect =
            Tsdl.Sdl.Rect.create ~x ~y ~w:cell_w ~h:cell_h
          in
          ignore (Tsdl.Sdl.set_render_draw_color renderer fr fg fb 255);
          ignore (Tsdl.Sdl.render_fill_rect renderer (Some rect));
          let (br, bg, bb) =
            if selected then c.dc_accent else c.dc_line
          in
          ignore (Tsdl.Sdl.set_render_draw_color renderer br bg bb 255);
          ignore (Tsdl.Sdl.render_draw_rect renderer (Some rect));
          let label =
            if code = "auto" then
              Locale.tr "translate.target_short_auto"
            else translate_language_label code
          in
          let label =
            let max_chars = 22 in
            let n = String.length label in
            let pos = ref 0 and count = ref 0 in
            while !pos < n && !count < max_chars do
              pos := Engine.utf8_next_pos label !pos;
              incr count
            done;
            if !pos >= n then label else String.sub label 0 !pos ^ "…"
          in
          let (tr, tg, tb) =
            if selected then c.dc_accent else c.dc_text
          in
          draw_fallback_text_line ~x_off:(x + 6) ~y_off:y renderer
            ~size:11 ~line_h:cell_h ~fg:(tr, tg, tb) label
        ) code_array);
  Sdl_area.update grid_area;
  Widget.add_connection grid_widget
    (Widget.connect_main grid_widget grid_widget
       (fun _ _ ev ->
         let kind = Trigger.event_kind ev in
         let button =
           if kind = `Mouse_button_down
           then Tsdl.Sdl.Event.get ev Tsdl.Sdl.Event.mouse_button_button
           else 0
         in
         if kind = `Finger_down || button = 1 then begin
           let mx, my = Mouse.pointer_pos ev in
           let x = mx - Layout.xpos grid_room in
           let y = my - Layout.ypos grid_room in
           let col = x / (cell_w + gap) in
           let row = y / (cell_h + gap) in
           let rx = x - col * (cell_w + gap) in
           let ry = y - row * (cell_h + gap) in
           if col >= 0 && col < cols && row >= 0 && row < rows
              && rx >= 0 && rx < cell_w && ry >= 0 && ry < cell_h
           then begin
             let idx = row * cols + col in
             if idx < total then begin
               let code = code_array.(idx) in
               selected_idx := Some idx;
               clear_error ();
               set_preview code;
               (match !input_ref with
                | Some inp when Input_field.get_text inp <> code ->
                    Input_field.set_text inp code
                | _ -> ());
               Sdl_area.update grid_area
             end
           end
         end)
       Trigger.buttons_down);
  let title_room =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) title)
  in
  let hint_rooms =
    wrapped_label_rooms ~w:content_w ~size:12 ~line_h:18
      ~fg:c.dc_muted hint
  in
  let preview_room =
    Layout.resident ~w:content_w ~h:20 preview_label
  in
  let error_room =
    Layout.resident ~w:content_w ~h:18 error_label
  in
  let cancel_w =
    dialog_button_width ~min_w:88 (Locale.tr "translate.cancel")
  in
  let apply_w =
    dialog_button_width ~min_w:88 (Locale.tr "translate.palette_apply")
  in
  let cancel_btn =
    make_dialog_button ~w:cancel_w ~h:30 ~text:(Locale.tr "translate.cancel")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let apply_btn =
    make_dialog_button ~w:apply_w ~h:30
      ~text:(Locale.tr "translate.palette_apply") ~primary:true
      ~action:(fun () -> submit ())
  in
  let footer =
    Layout.flat ~name:"translate_palette_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(max 0 (content_w - cancel_w - apply_w - 8)) ~h:30 ();
      cancel_btn;
      apply_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"translate_palette_popup" ~sep:8 ~hmargin:20
      ~vmargin:14 ~align:Draw.Min ~background:(dialog_card_background c)
      (title_room :: hint_rooms
       @ [dialog_separator ~w:content_w ~color:c.dc_line;
          grid_room;
          custom_row;
          preview_room;
          error_room;
          footer])
  in
  show_modal ~on_close:(fun () -> if not !resolved then on_cancel ()) popup;
  Sync.push (fun () -> (try Input_field.focus input with _ -> ()))

(** 翻译设置弹窗：选择翻译服务（Google / DeepL / OpenAI 兼容），配置 API Key /
    Base URL / 模型，以及选择目标语言（auto 表示中↔英自动互译） *)
let rec show_translate_settings_dialog ?(draft = None)
    () =
  let open Bogue in
  let c = dialog_colors () in
  let w = 520 in
  let content_w = w - 40 in
  let initial =
    match draft with
    | Some d -> d
    | None ->
        { td_provider = !translate_provider_ref;
          td_deepl_key = !translate_deepl_key_ref;
          td_openai_key = !translate_openai_key_ref;
          td_openai_base = !translate_openai_base_ref;
          td_openai_model = !translate_openai_model_ref }
  in
  let provider_ref = ref (Translate.normalize_provider initial.td_provider) in
  let deepl_key_ref = ref initial.td_deepl_key in
  let openai_key_ref = ref initial.td_openai_key in
  let openai_base_ref = ref initial.td_openai_base in
  let openai_model_ref = ref initial.td_openai_model in
  let deepl_input_ref : Input_field.t option ref = ref None in
  let openai_key_input_ref : Input_field.t option ref = ref None in
  let openai_base_input_ref : Input_field.t option ref = ref None in
  let openai_model_input_ref : Input_field.t option ref = ref None in
  let read_inputs () =
    (match !deepl_input_ref with
     | Some inp -> deepl_key_ref := Input_field.get_text inp
     | None -> ());
    (match !openai_key_input_ref with
     | Some inp -> openai_key_ref := Input_field.get_text inp
     | None -> ());
    (match !openai_base_input_ref with
     | Some inp -> openai_base_ref := Input_field.get_text inp
     | None -> ());
    (match !openai_model_input_ref with
     | Some inp -> openai_model_ref := Input_field.get_text inp
     | None -> ())
  in
  let make_draft provider =
    { td_provider = provider;
      td_deepl_key = !deepl_key_ref;
      td_openai_key = !openai_key_ref;
      td_openai_base = !openai_base_ref;
      td_openai_model = !openai_model_ref }
  in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:16 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "translate.settings_title"))
  in
  let provider_hint =
    match !provider_ref with
    | "deepl" -> Locale.tr "translate.deepl_hint"
    | "openai" -> Locale.tr "translate.openai_hint"
    | _ -> ""
  in
  let hint_text =
    if provider_hint = "" then Locale.tr "translate.settings_hint"
    else Locale.tr "translate.settings_hint" ^ "\n" ^ provider_hint
  in
  let hint_lines =
    wrapped_label_rooms ~w:content_w ~size:11 ~line_h:17
      ~fg:c.dc_muted hint_text
  in
  let hint =
    Layout.tower ~name:"translate_settings_hint" ~sep:2 ~margins:0
      ~align:Draw.Min hint_lines
  in
  let provider_label =
    Layout.resident ~w:content_w ~h:20
      (Widget.label ~size:12 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_accent) (Locale.tr "translate.provider_label"))
  in
  let provider_w = (content_w - 8) / 3 in
  let make_provider_button code label =
    let selected = !provider_ref = code in
    let text = (if selected then "● " else "○ ") ^ label in
    let fg = if selected then c.dc_accent else c.dc_text in
    let bg = if selected then c.dc_selected else c.dc_card in
    let lbl =
      Widget.label ~size:12 ~align:Draw.Center ~fg:(Draw.opaque fg) text
    in
    let btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label lbl)
        ~bg_on:(Style.opaque_bg c.dc_btn_press)
        ~bg_off:(Style.opaque_bg bg)
        ~bg_over:(Some (Style.opaque_bg
                          (if selected then c.dc_selected_hover
                           else c.dc_hover)))
        ~border_color:(Draw.opaque c.dc_line)
        ~action:(fun _ ->
          if !provider_ref <> code then begin
            read_inputs ();
            let d = make_draft code in
            close_modal ();
            show_translate_settings_dialog ~draft:(Some d) ()
          end)
        text
    in
    Layout.resident ~w:provider_w ~h:28 btn
  in
  let provider_row =
    Layout.flat ~name:"translate_provider_row" ~sep:4 ~margins:0 [
      make_provider_button "google" (Locale.tr "translate.provider_google");
      make_provider_button "deepl" (Locale.tr "translate.provider_deepl");
      make_provider_button "openai" (Locale.tr "translate.provider_openai");
    ]
  in
  let make_input_row ~(label_text : string) ~(prompt : string)
      ~(initial : string) ~(field : string ref) ~(max_chars : int)
      ~(input_slot : Input_field.t option ref) : Layout.t =
    let label_w = 96 in
    let input_w = content_w - label_w - 8 in
    let label_room =
      Layout.resident ~w:label_w ~h:30
        (Widget.label ~size:12 ~align:Draw.Min
           ~fg:(Draw.opaque c.dc_text) label_text)
    in
    let input =
      Input_field.create ~font_size:13 ~width:input_w ~height:30
        ~prompt ~max_chars
        ~filter:(fun s ->
          not (String.contains s '\n' || String.contains s '\r'))
        ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text ~prompt_rgb:c.dc_muted
        ~border_rgb:c.dc_input_border
        ~on_change:(fun t -> field := Input_field.get_text t)
        ~on_submit:(fun _ -> ()) initial
    in
    input_slot := Some input;
    let input_room =
      match Input_field.layout input with
      | Some r -> r
      | None -> Layout.empty ~w:input_w ~h:30 ()
    in
    Layout.flat ~name:"translate_field_row" ~sep:8 ~margins:0
      [label_room; input_room]
  in
  let field_rows =
    match !provider_ref with
    | "deepl" ->
        [ make_input_row ~label_text:(Locale.tr "translate.deepl_key_label")
            ~prompt:"xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx:fx"
            ~initial:!deepl_key_ref ~field:deepl_key_ref ~max_chars:512
            ~input_slot:deepl_input_ref ]
    | "openai" ->
        [ make_input_row ~label_text:(Locale.tr "translate.openai_base_label")
            ~prompt:"https://api.openai.com/v1"
            ~initial:!openai_base_ref ~field:openai_base_ref ~max_chars:512
            ~input_slot:openai_base_input_ref;
          make_input_row ~label_text:(Locale.tr "translate.openai_model_label")
            ~prompt:"gpt-4o-mini"
            ~initial:!openai_model_ref ~field:openai_model_ref ~max_chars:128
            ~input_slot:openai_model_input_ref;
          make_input_row ~label_text:(Locale.tr "translate.openai_key_label")
            ~prompt:"sk-..."
            ~initial:!openai_key_ref ~field:openai_key_ref ~max_chars:512
            ~input_slot:openai_key_input_ref ]
    | _ -> []
  in
  let fields =
    Layout.tower ~name:"translate_fields" ~sep:4 ~margins:0
      ~align:Draw.Min field_rows
  in
  let target_label =
    Layout.resident ~w:content_w ~h:20
      (Widget.label ~size:12 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_accent) (Locale.tr "translate.target_label"))
  in
  let target_btn_w = (content_w - 4) / 2 in
  let make_target_option (code, label) =
    let selected = !translate_target_ref = code in
    let text = (if selected then "● " else "○ ") ^ label in
    let fg = if selected then c.dc_accent else c.dc_text in
    let bg = if selected then c.dc_selected else c.dc_card in
    let lbl = Widget.label ~size:12 ~align:Draw.Min ~fg:(Draw.opaque fg) text in
    let btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label lbl)
        ~bg_on:(Style.opaque_bg c.dc_btn_press)
        ~bg_off:(Style.opaque_bg bg)
        ~bg_over:(Some (Style.opaque_bg
                          (if selected then c.dc_selected_hover
                           else c.dc_hover)))
        ~border_color:(Draw.opaque c.dc_line)
        ~action:(fun _ ->
          translate_target_ref := code;
          (match !db_ref with
           | Some db ->
               (try Db.save_setting db "translate_target" code with _ -> ())
           | None -> ());
          read_inputs ();
          let d = make_draft !provider_ref in
          close_modal ();
          show_translate_settings_dialog ~draft:(Some d) ())
        text
    in
    Layout.resident ~w:target_btn_w ~h:28 btn
  in
  let options = translate_target_options () in
  let rec pair_options = function
    | a :: b :: rest -> [a; b] :: pair_options rest
    | [a] -> [[a]]
    | [] -> []
  in
  let target_rows =
    List.map (fun pair ->
      Layout.flat ~name:"translate_target_row" ~sep:4 ~margins:0
        (List.map make_target_option pair)
    ) (pair_options options)
  in
  let target_grid =
    Layout.tower ~name:"translate_target_grid" ~sep:4 ~margins:0
      ~align:Draw.Min target_rows
  in
  let preset_target_selected = List.mem_assoc !translate_target_ref options in
  let custom_target_selected =
    (not preset_target_selected)
    && !translate_target_ref = !translate_custom_target_ref
  in
  let custom_target_label =
    let base = Locale.tr "translate.custom_target" in
    (if custom_target_selected then "● " else "○ ")
    ^ base ^ "：" ^ translate_language_label !translate_custom_target_ref
  in
  let custom_click_pending = ref false in
  let custom_click_last = ref 0.0 in
  let custom_click_gen = ref 0 in
  let custom_click_timeout : Timeout.t option ref = ref None in
  let cancel_custom_click () =
    incr custom_click_gen;
    (match !custom_click_timeout with
     | Some t -> Timeout.cancel t; custom_click_timeout := None
     | None -> ());
    custom_click_pending := false
  in
  let custom_draft () =
    read_inputs ();
    make_draft !provider_ref
  in
  let select_custom_target () =
    let d = custom_draft () in
    let code = !translate_custom_target_ref in
    translate_target_ref := code;
    (match !db_ref with
     | Some db ->
         (try Db.save_setting db "translate_target" code with _ -> ())
     | None -> ());
    close_modal ();
    show_translate_settings_dialog ~draft:(Some d) ()
  in
  let open_custom_palette () =
    let d = custom_draft () in
    close_modal ();
    show_translate_language_palette ~current:!translate_custom_target_ref
      ~title:(Locale.tr "translate.palette_title")
      ~hint:(Locale.tr "translate.palette_hint")
      ~on_cancel:(fun () ->
        show_translate_settings_dialog ~draft:(Some d) ())
      ~on_pick:(fun code ->
        translate_target_ref := code;
        translate_custom_target_ref := code;
        (match !db_ref with
         | Some db ->
             (try
                Db.save_setting db "translate_target" code;
                Db.save_setting db "translate_custom_target" code
              with _ -> ())
         | None -> ());
        show_translate_settings_dialog ~draft:(Some d) ())
  in
  let on_custom_click () =
    let now = Unix.gettimeofday () in
    if !custom_click_pending && now -. !custom_click_last <= 0.35 then begin
      cancel_custom_click ();
      open_custom_palette ()
    end else begin
      cancel_custom_click ();
      custom_click_last := now;
      custom_click_pending := true;
      let gen = !custom_click_gen in
      custom_click_timeout :=
        Some (Timeout.add 360 (fun () ->
          if gen = !custom_click_gen && !custom_click_pending then begin
            custom_click_pending := false;
            custom_click_timeout := None;
            select_custom_target ()
          end))
    end
  in
  let custom_target_btn =
    let fg =
      if custom_target_selected then c.dc_accent else c.dc_text
    in
    let bg =
      if custom_target_selected then c.dc_selected else c.dc_card
    in
    let lbl =
      Widget.label ~size:12 ~align:Draw.Center ~fg:(Draw.opaque fg)
        custom_target_label
    in
    let btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label lbl)
        ~bg_on:(Style.opaque_bg c.dc_btn_press)
        ~bg_off:(Style.opaque_bg bg)
        ~bg_over:(Some (Style.opaque_bg
                          (if custom_target_selected
                           then c.dc_selected_hover else c.dc_hover)))
        ~border_color:(Draw.opaque
                         (if custom_target_selected then c.dc_accent
                          else c.dc_line))
        ~action:(fun _ -> on_custom_click ())
        custom_target_label
    in
    Layout.resident ~w:content_w ~h:28 btn
  in
  let error_label =
    Widget.label ~size:12 ~align:Draw.Min
      ~fg:(Draw.opaque
             (if rgb_is_dark c.dc_card then (255, 140, 130)
              else (190, 60, 50)))
      ""
  in
  let error_room = Layout.resident ~w:content_w ~h:18 error_label in
  let cancel_w =
    dialog_button_width ~min_w:88 (Locale.tr "translate.cancel")
  in
  let save_w =
    dialog_button_width ~min_w:88 (Locale.tr "translate.save")
  in
  let cancel_btn =
    make_dialog_button ~w:cancel_w ~h:30 ~text:(Locale.tr "translate.cancel")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let save_btn =
    make_dialog_button ~w:save_w ~h:30 ~text:(Locale.tr "translate.save")
      ~primary:true
      ~action:(fun () ->
        read_inputs ();
        let p = !provider_ref in
        let d_key = translate_trim !deepl_key_ref in
        let o_key = translate_trim !openai_key_ref in
        let o_base = translate_trim !openai_base_ref in
        let o_model = translate_trim !openai_model_ref in
        let valid_url s =
          String.length s >= 7
          && (String.sub s 0 7 = "http://"
              || (String.length s >= 8 && String.sub s 0 8 = "https://"))
        in
        let err =
          match p with
          | "deepl" ->
              if d_key = "" then Some (Locale.tr "translate.error_deepl_key")
              else None
          | "openai" ->
              if o_key = "" then Some (Locale.tr "translate.error_openai_key")
              else if not (valid_url o_base) then
                Some (Locale.tr "translate.error_openai_base")
              else if o_model = "" then
                Some (Locale.tr "translate.error_openai_model")
              else None
          | _ -> None
        in
        match err with
        | Some msg ->
            Widget.set_text error_label msg;
            Widget.update error_label
        | None ->
            translate_provider_ref := p;
            translate_deepl_key_ref := d_key;
            translate_openai_key_ref := o_key;
            translate_openai_base_ref :=
              (if o_base = "" then Translate.default_config.base_url else o_base);
            translate_openai_model_ref :=
              (if o_model = "" then Translate.default_config.model else o_model);
            (match !db_ref with
             | Some db ->
                 (try
                    Db.save_setting db "translate_provider"
                      !translate_provider_ref;
                    Db.save_setting db "translate_deepl_key"
                      !translate_deepl_key_ref;
                    Db.save_setting db "translate_openai_key"
                      !translate_openai_key_ref;
                    Db.save_setting db "translate_openai_base"
                      !translate_openai_base_ref;
                    Db.save_setting db "translate_openai_model"
                      !translate_openai_model_ref
                  with _ -> ())
             | None -> ());
            close_modal ())
  in
  let footer =
    Layout.flat ~name:"translate_settings_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(max 0 (content_w - cancel_w - save_w - 8)) ~h:30 ();
      cancel_btn;
      save_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"translate_settings_popup" ~sep:6 ~hmargin:20 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c)
      ([title;
        dialog_separator ~w:content_w ~color:c.dc_line;
        hint;
        provider_label;
        provider_row]
       @ (if field_rows = [] then [] else [fields])
       @ [target_label;
          target_grid;
          custom_target_btn;
          error_room;
          footer])
  in
  show_modal ~on_close:(fun () -> cancel_custom_click ()) popup

let show_translation_loading_dialog ~(on_close : unit -> unit) () =
  let open Bogue in
  let c = dialog_colors () in
  let w = 340 in
  let content_w = w - 36 in
  let title =
    Layout.resident ~w:content_w ~h:24
      (Widget.label ~size:16 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "translate.loading"))
  in
  let msg_lines =
    wrapped_label_rooms ~w:content_w ~size:12 ~line_h:19
      ~fg:c.dc_muted (Locale.tr "translate.loading_hint")
  in
  let msg =
    Layout.tower ~name:"translate_loading_msg" ~sep:2 ~margins:0
      ~align:Draw.Min msg_lines
  in
  let popup =
    Layout.tower ~name:"translate_loading_popup" ~sep:8 ~hmargin:18 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      dialog_separator ~w:content_w ~color:c.dc_line;
      msg;
    ]
  in
  show_modal ~on_close popup

let show_translation_error_dialog (msg : string) =
  let msg =
    if msg = "DeepL does not support the selected target language" then
      Locale.tr "translate.error_deepl_lang"
    else msg
  in
  show_info_dialog (Locale.tr "translate.failed" ^ "\n" ^ msg)

(** 把译文保存为与选区锚定的笔记；已有同范围笔记时追加译文 *)
let save_translation_note ~(range : int * int * int)
    ~(highlight : Db.highlight option) (translated : string) : bool =
  match !db_ref with
  | Some db when cur_book_id () <> "" ->
      let ch, s, e = range in
      let highlight_id =
        Option.map (fun (h : Db.highlight) -> h.Db.h_id) highlight
      in
      let existing = host_find_note_for_range ?highlight_id ch s e in
      let ok = ref false in
      (match existing with
       | Some (n : Db.note) ->
           let old = String.trim n.Db.n_content in
           let content =
             if old = "" then translated
             else if old = translated then old
             else old ^ "\n\n" ^ translated
           in
           (try
              Db.update_note db n.Db.n_id content;
              ok := true
            with _ -> ());
           if !ok then begin
             Hashtbl.remove collapsed_note_ids n.Db.n_id;
             focused_note_id := Some n.Db.n_id;
             focused_highlight_id := None;
             scroll_to_focused_ref := true
           end
       | None ->
           (try
              let nid =
                Db.add_note ~chapter_index:ch ~char_offset:s
                  ~char_end_offset:e db (cur_book_id ())
                  (cur_page_1 ()) highlight_id translated
              in
              if nid >= 0 then begin
                ok := true;
                Hashtbl.remove collapsed_note_ids nid;
                focused_note_id := Some nid;
                focused_highlight_id := None;
                scroll_to_focused_ref := true
              end
            with _ -> ()));
      if !ok then begin
        !ensure_notes_visible_ref ();
        host_refresh_page_notes ();
        host_render_underlines_only ();
        !refresh_notes_ref ()
      end;
      !ok
  | _ -> false

(** 记录一次成功的翻译到翻译历史（仅保留最近 200 条） *)
let record_translation_history (r : Translate.translation) : unit =
  match !db_ref with
  | Some db ->
      let book_id = try cur_book_id () with _ -> "" in
      (try
         ignore
           (Db.add_translation_history db ~book_id
              ~source_text:r.Translate.source_text
              ~translated_text:r.Translate.translated_text
              ~detected_lang:r.Translate.detected_lang
              ~target_lang:r.Translate.target_lang
              ~provider:r.Translate.provider ())
       with _ -> ())
  | None -> ()

type translate_result_view =
  | Translate_done of Translate.translation
  | Translate_pending of {
      pv_source : string;
      pv_detected : string;
      pv_provider : string;
      pv_truncated : bool;
      pv_keep_h : int;
      pv_request_gen : int;
    }

(** 翻译结果弹窗：显示原文/译文与翻译服务，可直接点击目标语言按钮重新翻译；
    重新翻译时留在当前弹窗内，把译文清为 "..." 进度并在结果返回后原位更新 *)
let rec show_translation_result_dialog ~(on_save : string -> bool)
    ~(target_pref : string) (view : translate_result_view) =
  let open Bogue in
  let c = dialog_colors () in
  let w = 520 in
  let content_w = w - 40 in
  let (source_text, detected_lang, provider_name, truncated_flag) =
    match view with
    | Translate_done r ->
        (r.Translate.source_text, r.Translate.detected_lang,
         r.Translate.provider, r.Translate.truncated)
    | Translate_pending p ->
        (p.pv_source, p.pv_detected, p.pv_provider, p.pv_truncated)
  in
  let target_lang_code =
    match view with
    | Translate_done r -> r.Translate.target_lang
    | Translate_pending _ -> target_pref
  in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:18 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "translate.title"))
  in
  let subtitle_text =
    let s =
      Printf.sprintf "%s → %s  ·  %s"
        (translate_language_label detected_lang)
        (translate_language_label target_lang_code)
        provider_name
    in
    if String.length s > 120 then String.sub s 0 120 else s
  in
  let subtitle =
    Layout.resident ~w:content_w ~h:18
      (Widget.label ~size:11 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_muted) subtitle_text)
  in
  let heading key =
    Layout.resident ~w:content_w ~h:20
      (Widget.label ~size:12 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_accent) (Locale.tr key))
  in
  let source_lines =
    wrapped_fallback_label_rooms ~w:content_w ~size:12 ~line_h:19
      ~fg:c.dc_muted ~bg:c.dc_card (Locale.display_current source_text)
  in
  let pending_dots_label =
    match view with
    | Translate_done _ -> None
    | Translate_pending _ ->
        Some
          (Widget.label ~size:14 ~align:Draw.Min
             ~fg:(Draw.opaque c.dc_text) ".")
  in
  let result_lines =
    match view with
    | Translate_done r ->
        wrapped_fallback_label_rooms ~w:content_w ~size:14 ~line_h:22
          ~fg:c.dc_text ~bg:c.dc_card (Locale.display_current r.Translate.translated_text)
    | Translate_pending _ ->
        (match pending_dots_label with
         | Some lbl -> [Layout.resident ~w:content_w ~h:22 lbl]
         | None -> [])
  in
  let trunc_note =
    if truncated_flag then
      let fmt =
        try Scanf.format_from_string (Locale.tr "translate.truncated") "%d"
        with _ -> "Only the first %d characters were translated."
      in
      wrapped_label_rooms ~w:content_w ~size:11 ~line_h:17
        ~fg:c.dc_muted (Printf.sprintf fmt Translate.max_chars)
    else []
  in
  let items =
    [heading "translate.source_label"]
    @ source_lines
    @ [heading "translate.result_label"]
    @ result_lines
    @ trunc_note
  in
  let total_h =
    List.fold_left (fun acc l -> acc + Layout.height l + 4) 0 items
  in
  let clip_h =
    match view with
    | Translate_done _ -> max 60 (min 280 total_h)
    | Translate_pending p -> max 60 (min 280 p.pv_keep_h)
  in
  let content =
    Layout.tower ~name:"translate_result_content" ~sep:4 ~margins:2
      ~align:Draw.Min items
  in
  let clip =
    Layout.make_clip ~w:content_w ~h:clip_h ~scrollbar:(total_h > clip_h)
      content
  in
  Layout.set_background clip (Some (Layout.opaque_bg c.dc_card));
  let retranslate_label =
    Layout.resident ~w:content_w ~h:18
      (Widget.label ~size:11 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_muted) (Locale.tr "translate.retranslate_label"))
  in
  let retranslate_to ?(update_custom = false) (new_target : string) =
    translate_target_ref := new_target;
    if update_custom then translate_custom_target_ref := new_target;
    let cfg = current_translate_config () in
    match translate_config_error_localized cfg with
    | Some msg -> show_info_dialog msg
    | None ->
        (match !db_ref with
         | Some db ->
             (try
                Db.save_setting db "translate_target" new_target;
                if update_custom then
                  Db.save_setting db "translate_custom_target" new_target
              with _ -> ())
         | None -> ());
        incr translate_request_gen;
        let gen = !translate_request_gen in
        translate_result_stash_ref := None;
        let pending_view =
          Translate_pending {
            pv_source = source_text;
            pv_detected = detected_lang;
            pv_provider = provider_name;
            pv_truncated = truncated_flag;
            pv_keep_h = clip_h;
            pv_request_gen = gen;
          }
        in
        show_translation_result_dialog ~on_save ~target_pref:new_target
          pending_view;
        ignore (Thread.create (fun () ->
          let result =
            try
              Translate.translate ~config:cfg ~target_pref:new_target
                ~text:source_text
            with exn -> Error (Printexc.to_string exn)
          in
          (try
             Sync.push (fun () ->
               if gen = !translate_request_gen then
                 match result with
                 | Ok r ->
                     let r =
                       { r with Translate.truncated = truncated_flag }
                     in
                     record_translation_history r;
                     if !translate_result_active_ref then
                       show_translation_result_dialog ~on_save
                         ~target_pref:new_target (Translate_done r)
                     else
                       translate_result_stash_ref :=
                         Some (gen, new_target, r)
                 | Error msg -> show_translation_error_dialog msg)
           with _ -> ())) ())
  in
  let options = translate_target_options () in
  let preset_codes = List.map fst options in
  let custom_target_selected = not (List.mem target_pref preset_codes) in
  let count = List.length options in
  let sep = 4 in
  let target_btn_w = (content_w - (count - 1) * sep) / count in
  let make_target_button (code, _label) =
    let selected = target_pref = code in
    let text = translate_target_short_label code in
    let fg = if selected then c.dc_accent else c.dc_text in
    let bg = if selected then c.dc_selected else c.dc_btn in
    let lbl = Widget.label ~size:11 ~align:Draw.Center ~fg:(Draw.opaque fg) text in
    let btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label lbl)
        ~bg_on:(Style.opaque_bg c.dc_btn_press)
        ~bg_off:(Style.opaque_bg bg)
        ~bg_over:(Some (Style.opaque_bg
                          (if selected then c.dc_selected_hover
                           else c.dc_btn_hover)))
        ~border_color:(Draw.opaque (if selected then c.dc_accent else c.dc_line))
        ~action:(fun _ ->
          if code <> target_pref then retranslate_to code)
        text
    in
    Layout.resident ~w:target_btn_w ~h:26 btn
  in
  let target_row =
    Layout.flat ~name:"translate_target_selector" ~sep ~hmargin:0 ~vmargin:0
      (List.map make_target_button options)
  in
  let custom_click_pending = ref false in
  let custom_click_last = ref 0.0 in
  let custom_click_gen = ref 0 in
  let custom_click_timeout : Timeout.t option ref = ref None in
  let cancel_custom_click () =
    incr custom_click_gen;
    (match !custom_click_timeout with
     | Some t -> Timeout.cancel t; custom_click_timeout := None
     | None -> ());
    custom_click_pending := false
  in
  let restore_result_view () =
    match view with
    | Translate_done _ ->
        show_translation_result_dialog ~on_save ~target_pref view
    | Translate_pending p ->
        (match !translate_result_stash_ref with
         | Some (g, tp, r) when g = p.pv_request_gen ->
             translate_result_stash_ref := None;
             show_translation_result_dialog ~on_save ~target_pref:tp
               (Translate_done r)
         | _ ->
             show_translation_result_dialog ~on_save ~target_pref view)
  in
  let select_custom_target () =
    let code = !translate_custom_target_ref in
    if code <> target_pref then retranslate_to code
  in
  let open_custom_palette () =
    translate_result_switching_ref := true;
    translate_result_active_ref := false;
    close_modal ();
    translate_result_switching_ref := false;
    show_translate_language_palette ~current:!translate_custom_target_ref
      ~title:(Locale.tr "translate.palette_title")
      ~hint:(Locale.tr "translate.palette_hint")
      ~on_cancel:restore_result_view
      ~on_pick:(fun code ->
        translate_custom_target_ref := code;
        if code <> target_pref then
          retranslate_to ~update_custom:true code
        else begin
          translate_target_ref := code;
          (match !db_ref with
           | Some db ->
               (try
                  Db.save_setting db "translate_target" code;
                  Db.save_setting db "translate_custom_target" code
                with _ -> ())
           | None -> ());
          restore_result_view ()
        end)
  in
  let on_custom_click () =
    let now = Unix.gettimeofday () in
    if !custom_click_pending && now -. !custom_click_last <= 0.35 then begin
      cancel_custom_click ();
      open_custom_palette ()
    end else begin
      cancel_custom_click ();
      custom_click_last := now;
      custom_click_pending := true;
      let gen = !custom_click_gen in
      custom_click_timeout :=
        Some (Timeout.add 360 (fun () ->
          if gen = !custom_click_gen && !custom_click_pending then begin
            custom_click_pending := false;
            custom_click_timeout := None;
            select_custom_target ()
          end))
    end
  in
  let custom_target_text =
    (if custom_target_selected then "● " else "○ ")
    ^ "... " ^ translate_language_label !translate_custom_target_ref
  in
  let custom_target_row =
    let fg = if custom_target_selected then c.dc_accent else c.dc_text in
    let bg = if custom_target_selected then c.dc_selected else c.dc_card in
    let lbl =
      Widget.label ~size:12 ~align:Draw.Center ~fg:(Draw.opaque fg)
        custom_target_text
    in
    let btn =
      Widget.button ~kind:Button.Trigger
        ~label:(Widget.get_label lbl)
        ~bg_on:(Style.opaque_bg c.dc_btn_press)
        ~bg_off:(Style.opaque_bg bg)
        ~bg_over:(Some (Style.opaque_bg
                          (if custom_target_selected
                           then c.dc_selected_hover else c.dc_hover)))
        ~border_color:(Draw.opaque
                         (if custom_target_selected then c.dc_accent
                          else c.dc_line))
        ~action:(fun _ -> on_custom_click ())
        custom_target_text
    in
    Layout.resident ~w:content_w ~h:26 btn
  in
  let translated_text_opt =
    match view with
    | Translate_done r -> Some r.Translate.translated_text
    | Translate_pending _ -> None
  in
  let copy_w =
    dialog_button_width ~min_w:92 (Locale.tr "translate.copy")
  in
  let save_w =
    dialog_button_width ~min_w:104 (Locale.tr "translate.save_note")
  in
  let close_w =
    dialog_button_width ~min_w:84 (Locale.tr "translate.close")
  in
  let copy_btn =
    make_dialog_button ~w:copy_w ~h:30 ~text:(Locale.tr "translate.copy")
      ~primary:false
      ~action:(fun () ->
        match translated_text_opt with
        | Some text ->
            (try ignore (Tsdl.Sdl.set_clipboard_text text) with _ -> ());
            close_modal ()
        | None -> ())
  in
  let save_btn =
    make_dialog_button ~w:save_w ~h:30 ~text:(Locale.tr "translate.save_note")
      ~primary:(translated_text_opt <> None)
      ~action:(fun () ->
        match translated_text_opt with
        | Some text ->
            close_modal ();
            let saved = on_save text in
            if not saved then
              show_info_dialog (Locale.tr "translate.save_failed")
        | None -> ())
  in
  let close_btn =
    make_dialog_button ~w:close_w ~h:30 ~text:(Locale.tr "translate.close")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let buttons_w = copy_w + save_w + close_w + 16 in
  let footer =
    Layout.flat ~name:"translate_result_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(max 0 (content_w - buttons_w)) ~h:30 ();
      copy_btn;
      save_btn;
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"translate_result_popup" ~sep:9 ~hmargin:20 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      subtitle;
      dialog_separator ~w:content_w ~color:c.dc_line;
      clip;
      retranslate_label;
      target_row;
      custom_target_row;
      footer;
    ]
  in
  let dots_timeout : Timeout.t option ref = ref None in
  let dots_gen = ref 0 in
  let stop_dots () =
    incr dots_gen;
    (match !dots_timeout with
     | Some t -> Timeout.cancel t; dots_timeout := None
     | None -> ())
  in
  let start_dots () =
    match pending_dots_label with
    | None -> ()
    | Some lbl ->
        stop_dots ();
        let gen = !dots_gen in
        let count = ref 1 in
        let rec tick () =
          if gen = !dots_gen then begin
            Widget.set_text lbl (String.make !count '.');
            Widget.update lbl;
            count := if !count >= 3 then 1 else !count + 1;
            dots_timeout :=
              Some (Timeout.add 420 (fun () ->
                dots_timeout := None;
                tick ()))
          end
        in
        tick ()
  in
  let handle_close () =
    cancel_custom_click ();
    stop_dots ();
    if not !translate_result_switching_ref then begin
      translate_result_active_ref := false;
      incr translate_request_gen;
      translate_result_stash_ref := None
    end
  in
  translate_result_switching_ref := true;
  show_modal ~on_close:handle_close popup;
  translate_result_switching_ref := false;
  translate_result_active_ref := true;
  start_dots ()

let translate_single_line (s : string) : string =
  let b = Buffer.create (String.length s) in
  String.iter (fun ch ->
    match ch with
    | '\n' | '\r' | '\t' -> Buffer.add_char b ' '
    | _ -> Buffer.add_char b ch) s;
  String.trim (Buffer.contents b)

let translate_truncate_text (s : string) (max_chars : int) : string =
  let n = String.length s in
  let pos = ref 0 and count = ref 0 in
  while !pos < n && !count < max_chars do
    pos := Engine.utf8_next_pos s !pos;
    incr count
  done;
  if !pos >= n then s else String.sub s 0 !pos ^ "…"

(** 把历史中的译文保存为当前页普通笔记（不带选区锚点） *)
let save_history_as_plain_note (h : Db.translation_history) : bool =
  match !db_ref with
  | Some db when cur_book_id () <> "" ->
      (try
         let nid =
           Db.add_note db (cur_book_id ()) (cur_page_1 ()) None
             h.Db.th_translated_text
         in
         if nid >= 0 then begin
           Hashtbl.remove collapsed_note_ids nid;
           focused_note_id := Some nid;
           focused_highlight_id := None;
           scroll_to_focused_ref := true;
           !ensure_notes_visible_ref ();
           host_refresh_page_notes ();
           host_render_underlines_only ();
           !refresh_notes_ref ();
           true
         end else false
       with _ -> false)
  | _ -> false

(** 翻译历史列表与详情弹窗 *)
let rec show_translate_history_dialog () =
  let entries =
    match !db_ref with
    | Some db -> (try Db.get_translation_history db ~limit:100 () with _ -> [])
    | None -> []
  in
  if entries = [] then
    show_info_dialog (Locale.tr "translate.history_empty")
  else begin
    let open Bogue in
    let c = dialog_colors () in
    let w = 560 in
    let content_w = w - 40 in
    let title =
      Layout.resident ~w:content_w ~h:26
        (Widget.label ~size:18 ~align:Draw.Min
           ~fg:(Draw.opaque c.dc_text) (Locale.tr "translate.history_title"))
    in
    let row_text (h : Db.translation_history) =
      let time =
        let t = String.trim h.Db.th_created_at in
        if String.length t >= 16 then String.sub t 0 16 else t
      in
      let pair =
        Printf.sprintf "%s → %s"
          (translate_language_label h.Db.th_detected_lang)
          (translate_language_label h.Db.th_target_lang)
      in
      let summary =
        Printf.sprintf "%s  [%s]  %s  →  %s"
          time pair
          (translate_single_line h.Db.th_source_text)
          (translate_single_line h.Db.th_translated_text)
      in
      translate_truncate_text summary 82
    in
    let make_entry (h : Db.translation_history) =
      let text = row_text h in
      let lbl =
        make_fallback_label ~size:12 ~align:Draw.Min
          ~fg:(Draw.opaque c.dc_text) text
      in
      let btn =
        Widget.button ~kind:Button.Trigger
          ~label:(Widget.get_label lbl)
          ~bg_on:(Style.opaque_bg c.dc_btn_press)
          ~bg_off:(Style.opaque_bg c.dc_card)
          ~bg_over:(Some (Style.opaque_bg c.dc_hover))
          ~border_color:(Draw.opaque c.dc_line)
          ~action:(fun _ ->
            close_modal ();
            show_translation_history_detail h)
          text
      in
      let row_btn = Layout.resident ~w:(content_w - 40) ~h:30 btn in
      let del_lbl =
        Widget.label ~size:12 ~align:Draw.Center
          ~fg:(Draw.opaque c.dc_text) "×"
      in
      let del_btn =
        Widget.button ~kind:Button.Trigger
          ~label:(Widget.get_label del_lbl)
          ~bg_on:(Style.opaque_bg c.dc_btn_press)
          ~bg_off:(Style.opaque_bg c.dc_btn)
          ~bg_over:(Some (Style.opaque_bg c.dc_btn_hover))
          ~border_color:(Draw.opaque c.dc_line)
          ~action:(fun _ ->
            (match !db_ref with
             | Some db ->
                 (try Db.delete_translation_history db h.Db.th_id with _ -> ())
             | None -> ());
            close_modal ();
            show_translate_history_dialog ())
          "×"
      in
      Layout.flat ~name:"translate_history_row" ~sep:4 ~margins:0
        [row_btn; Layout.resident ~w:32 ~h:30 del_btn]
    in
    let rows = List.map make_entry entries in
    let content =
      Layout.tower ~name:"translate_history_list" ~sep:4 ~margins:2 rows
    in
    let total_h = List.length rows * 34 + 4 in
    let clip_h = max 60 (min 320 total_h) in
    let clip =
      Layout.make_clip ~w:content_w ~h:clip_h ~scrollbar:(total_h > clip_h)
        content
    in
    Layout.set_background clip (Some (Layout.opaque_bg c.dc_card));
    let clear_w =
      dialog_button_width ~min_w:108 (Locale.tr "translate.history_clear")
    in
    let close_w =
      dialog_button_width ~min_w:84 (Locale.tr "translate.close")
    in
    let clear_btn =
      make_dialog_button ~w:clear_w ~h:30 ~text:(Locale.tr "translate.history_clear")
        ~primary:false
        ~action:(fun () ->
          (match !db_ref with
           | Some db -> (try Db.clear_translation_history db with _ -> ())
           | None -> ());
          close_modal ();
          show_info_dialog (Locale.tr "translate.history_cleared"))
    in
    let close_btn =
      make_dialog_button ~w:close_w ~h:30 ~text:(Locale.tr "translate.close")
        ~primary:true ~action:(fun () -> close_modal ())
    in
    let footer =
      Layout.flat ~name:"translate_history_footer" ~sep:8 ~margins:0 [
        clear_btn;
        Layout.empty ~w:(max 0 (content_w - clear_w - 8 - close_w)) ~h:30 ();
        close_btn;
      ]
    in
    let popup =
      Layout.tower ~name:"translate_history_popup" ~sep:8 ~hmargin:20 ~vmargin:14
        ~align:Draw.Min ~background:(dialog_card_background c) [
        title;
        dialog_separator ~w:content_w ~color:c.dc_line;
        clip;
        footer;
      ]
    in
    show_modal popup
  end

and show_translation_history_detail (h : Db.translation_history) =
  let open Bogue in
  let c = dialog_colors () in
  let w = 560 in
  let content_w = w - 40 in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:18 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text)
         (Locale.tr "translate.history_detail_title"))
  in
  let subtitle_text =
    let s =
      Printf.sprintf "%s  ·  %s → %s  ·  %s"
        (String.trim h.Db.th_created_at)
        (translate_language_label h.Db.th_detected_lang)
        (translate_language_label h.Db.th_target_lang)
        h.Db.th_provider
    in
    translate_truncate_text s 76
  in
  let subtitle =
    Layout.resident ~w:content_w ~h:18
      (Widget.label ~size:11 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_muted) subtitle_text)
  in
  let heading key =
    Layout.resident ~w:content_w ~h:20
      (Widget.label ~size:12 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_accent) (Locale.tr key))
  in
  let source_lines =
    wrapped_fallback_label_rooms ~w:content_w ~size:12 ~line_h:19
      ~fg:c.dc_muted ~bg:c.dc_card (Locale.display_current h.Db.th_source_text)
  in
  let result_lines =
    wrapped_fallback_label_rooms ~w:content_w ~size:14 ~line_h:22
      ~fg:c.dc_text ~bg:c.dc_card (Locale.display_current h.Db.th_translated_text)
  in
  let items =
    [heading "translate.source_label"] @ source_lines
    @ [heading "translate.result_label"] @ result_lines
  in
  let total_h =
    List.fold_left (fun acc l -> acc + Layout.height l + 4) 0 items
  in
  let clip_h = max 60 (min 300 total_h) in
  let content =
    Layout.tower ~name:"translate_history_detail_content" ~sep:4 ~margins:2
      ~align:Draw.Min items
  in
  let clip =
    Layout.make_clip ~w:content_w ~h:clip_h ~scrollbar:(total_h > clip_h)
      content
  in
  Layout.set_background clip (Some (Layout.opaque_bg c.dc_card));
  let copy_w =
    dialog_button_width ~min_w:92 (Locale.tr "translate.copy")
  in
  let save_w =
    dialog_button_width ~min_w:104 (Locale.tr "translate.history_save_note")
  in
  let delete_w =
    dialog_button_width ~min_w:76 (Locale.tr "translate.history_delete")
  in
  let close_w =
    dialog_button_width ~min_w:84 (Locale.tr "translate.close")
  in
  let copy_btn =
    make_dialog_button ~w:copy_w ~h:30 ~text:(Locale.tr "translate.copy")
      ~primary:false
      ~action:(fun () ->
        (try ignore (Tsdl.Sdl.set_clipboard_text h.Db.th_translated_text)
         with _ -> ());
        close_modal ())
  in
  let save_btn =
    make_dialog_button ~w:save_w ~h:30 ~text:(Locale.tr "translate.history_save_note")
      ~primary:true
      ~action:(fun () ->
        if save_history_as_plain_note h then begin
          close_modal ();
          show_info_dialog (Locale.tr "translate.history_saved_note")
        end else
          show_info_dialog (Locale.tr "translate.history_save_failed"))
  in
  let delete_btn =
    make_dialog_button ~w:delete_w ~h:30 ~text:(Locale.tr "translate.history_delete")
      ~primary:false
      ~action:(fun () ->
        (match !db_ref with
         | Some db ->
             (try Db.delete_translation_history db h.Db.th_id with _ -> ())
         | None -> ());
        close_modal ();
        show_translate_history_dialog ())
  in
  let close_btn =
    make_dialog_button ~w:close_w ~h:30 ~text:(Locale.tr "translate.close")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let buttons_w = copy_w + save_w + delete_w + close_w + 24 in
  let footer =
    Layout.flat ~name:"translate_history_detail_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(max 0 (content_w - buttons_w)) ~h:30 ();
      copy_btn;
      save_btn;
      delete_btn;
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"translate_history_detail_popup" ~sep:8 ~hmargin:20
      ~vmargin:14 ~align:Draw.Min ~background:(dialog_card_background c) [
      title;
      subtitle;
      dialog_separator ~w:content_w ~color:c.dc_line;
      clip;
      footer;
    ]
  in
  show_modal popup

(** 通用在线翻译入口：显示加载弹窗，后台线程请求，完成后显示结果；
    on_save 决定「保存为笔记」如何落库（文本选区笔记或固定页区域笔记） *)
let start_translation_text_impl ~(target_override : string option)
    ~(text : string) ~(on_save : string -> bool) =
  if String.trim text = "" then
    show_info_dialog (Locale.tr "translate.empty")
  else begin
    let target_pref =
      match target_override with
      | Some t ->
          translate_target_ref := t;
          (match !db_ref with
           | Some db ->
               (try Db.save_setting db "translate_target" t with _ -> ())
           | None -> ());
          t
      | None -> !translate_target_ref
    in
    let cfg = current_translate_config () in
    match translate_config_error_localized cfg with
    | Some msg -> show_info_dialog msg
    | None ->
        incr translate_request_gen;
        let gen = !translate_request_gen in
        show_translation_loading_dialog
          ~on_close:(fun () ->
            if gen = !translate_request_gen then incr translate_request_gen)
          ();
        ignore (Thread.create (fun () ->
          let result =
            try Translate.translate ~config:cfg ~target_pref ~text
            with exn -> Error (Printexc.to_string exn)
          in
          (try
             Bogue.Sync.push (fun () ->
               if gen = !translate_request_gen then
                 match result with
                 | Ok r ->
                     record_translation_history r;
                     show_translation_result_dialog ~on_save ~target_pref
                       (Translate_done r)
                 | Error msg -> show_translation_error_dialog msg)
           with _ -> ())) ())
  end

let start_translation_text ~(text : string) ~(on_save : string -> bool) =
  start_translation_text_impl ~target_override:None ~text ~on_save

(** 右键「翻译」入口：选区文字 -> 译文可保存为选区笔记 *)
let start_translation (ch, s, e) =
  let text = host_selected_text ch s e in
  let range = (ch, s, e) in
  let highlight = host_find_highlight_for_range ch s e in
  start_translation_text ~text
    ~on_save:(fun translated ->
      save_translation_note ~range ~highlight translated)

let () = start_translation_ref := start_translation
