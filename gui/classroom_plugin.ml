(** 课堂模式内置 GUI 插件：模式入口、创建/加入课堂、右侧课堂页签、
    跟随教师翻页、教师高亮浮层、课堂讨论、课堂投票与随堂测验（含连线/排序/数值题型）。 *)

open Gui_plugin_intf
open Runtime_state
open Ui_dialogs
open Classroom_protocol
open Classroom_session

include Gui_plugin_intf.Defaults

(* ── 全局状态 ── *)

let session_ref : Classroom_session.t option ref = ref None
let context_ref : gui_context option ref = ref None
let poll_timer_ref : Bogue.Timeout.t option ref = ref None
let polling_ref = ref false
let last_version_ref = ref (-1)
let chat_draft_ref = ref ""
let teacher_quiz_ref : quiz option ref = ref None
let last_quiz_dialog_id : string option ref = ref None
let follow_jump_ref = ref false
let teacher_pub_sig_ref = ref ""
let last_remote_sig_ref = ref ""
let last_voice_sig_ref = ref ""
let chat_input_ref : Input_field.t option ref = ref None

let load_setting (k : string) : string option =
  match !context_ref with
  | Some ctx -> (try ctx.load_setting k with _ -> None)
  | None -> None

let save_setting (k : string) (v : string) : unit =
  match !context_ref with
  | Some ctx -> (try ctx.save_setting k v with _ -> ())
  | None -> ()

let load_voice_dsp_settings () : unit =
  let enabled k =
    match load_setting k with Some "0" -> false | _ -> true
  in
  Classroom_voice.set_dsp_config
    ~aec:(enabled "classroom_audio_aec")
    ~ns:(enabled "classroom_audio_ns")
    ~agc:(enabled "classroom_audio_agc")

let apply_custom_ca_setting (path : string) : (unit, string) result =
  let p = String.trim path in
  if p = "" then begin
    Tls_support.set_custom_ca_file None;
    Ok ()
  end else
    match Tls_support.validate_ca_file p with
    | Error _ as e -> e
    | Ok () ->
        Tls_support.set_custom_ca_file (Some p);
        Ok ()

let theme_panel_colors (ctx : gui_context) =
  let theme = Styles.get_theme (ctx.theme ()) in
  let bg = theme.Styles.sidebar_bg in
  let fg = theme.Styles.text_color in
  let accent = theme.Styles.accent_color in
  let muted = Ui_colors.rgb_mix fg bg 0.55 in
  (bg, fg, accent, muted)

let current_book_info (ctx : gui_context) : book_info =
  match ctx.current_book () with
  | None -> empty_book
  | Some b ->
      let fp = Classroom_protocol.book_fingerprint b.Plugin_intf.file_path in
      {
        bi_hash = fp;
        bi_title = b.Plugin_intf.title;
        bi_author = b.Plugin_intf.author;
      }

let current_page_highlights () : highlight list =
  List.filter_map (fun (h : Db.highlight) ->
    if h.Db.h_end_offset > h.Db.h_start_offset then
      Some {
        hl_chapter = h.Db.h_chapter_index;
        hl_start = h.Db.h_start_offset;
        hl_end = h.Db.h_end_offset;
        hl_color = h.Db.h_color;
        hl_style = h.Db.h_style;
        (* 合规：高亮只传位置和样式，不把教材正文片段发到网络 *)
      }
    else None) !page_highlights

let highlights_sig (hs : highlight list) : string =
  String.concat "|"
    (List.map (fun h ->
       Printf.sprintf "%d:%d:%d:%s:%s"
         h.hl_chapter h.hl_start h.hl_end h.hl_color h.hl_style) hs)

let clear_classroom_highlights () =
  if !classroom_highlights_ref <> [] then begin
    classroom_highlights_ref := [];
    (try !redraw_highlights_ref () with _ -> ())
  end

let local_addresses ~(port : int) : string =
  let hostname = try Unix.gethostname () with _ -> "" in
  let ips =
    try
      if hostname = "" then []
      else
        Unix.getaddrinfo hostname ""
          [Unix.AI_FAMILY Unix.PF_INET]
        |> List.filter_map (fun ai ->
             match ai.Unix.ai_addr with
             | Unix.ADDR_INET (addr, _) -> Some (Unix.string_of_inet_addr addr)
             | _ -> None)
    with _ -> []
  in
  let ips =
    ips
    |> List.filter (fun ip -> ip <> "127.0.0.1" && ip <> "0.0.0.0")
    |> List.sort_uniq compare
  in
  let all =
    List.map (fun ip -> ip ^ ":" ^ string_of_int port) ips
    @ ["127.0.0.1:" ^ string_of_int port]
  in
  String.concat ", " all

(* ── 会话助手 ── *)

let book_matches (ctx : gui_context) (snap : Classroom_session.snapshot) : bool =
  if snap.snap_book.bi_hash = "" then true
  else
    let local = (current_book_info ctx).bi_hash in
    local <> "" && local = snap.snap_book.bi_hash

let publish_teacher_now (ctx : gui_context) (t : Classroom_session.t)
    ~(force : bool) : unit =
  if Classroom_session.role t = Classroom_session.Teacher then begin
    let page = ctx.current_page () in
    let total = ctx.total_pages () in
    let book = current_book_info ctx in
    let highlights = current_page_highlights () in
    let snap = Classroom_session.snapshot t in
    if snap.snap_status = Classroom_session.Connected then begin
      let sigv =
        Printf.sprintf "%d|%d|%s|%b|%s" page total book.bi_hash
          snap.snap_locked (highlights_sig highlights)
      in
      if force || sigv <> !teacher_pub_sig_ref then begin
        teacher_pub_sig_ref := sigv;
        Classroom_session.publish_beacon t ~page
          ~total_pages:total ~book ~highlights
      end
    end
  end

let update_student_overlay (ctx : gui_context) (snap : Classroom_session.snapshot) :
    unit =
  let highlights =
    if snap.snap_role = Classroom_session.Student
       && snap.snap_status = Classroom_session.Connected
       && book_matches ctx snap
    then snap.snap_highlights
    else []
  in
  let sigv = highlights_sig highlights in
  if sigv <> !last_remote_sig_ref then begin
    last_remote_sig_ref := sigv;
    classroom_highlights_ref :=
      List.map (fun (h : highlight) ->
        {
          chl_chapter = h.hl_chapter;
          chl_start = h.hl_start;
          chl_end = h.hl_end;
          chl_color = h.hl_color;
          chl_style = h.hl_style;
        }) highlights;
    (try !redraw_highlights_ref () with _ -> ())
  end

let sync_student_follow (ctx : gui_context) (snap : Classroom_session.snapshot) :
    unit =
  if snap.snap_role = Classroom_session.Student
     && snap.snap_status = Classroom_session.Connected
     && book_matches ctx snap
     && (snap.snap_follow || snap.snap_locked)
  then begin
    let target = snap.snap_page in
    let total = ctx.total_pages () in
    if target >= 1 && total > 0 && target <= total
       && ctx.current_page () <> target then begin
      follow_jump_ref := true;
      (try !go_page_abs_ref target with _ -> ());
      follow_jump_ref := false
    end
  end

let refresh_ui () =
  (* 刷新右侧栏会重建布局与聊天输入框；若聊天框正在输入，先无提交地注销旧输入框，
     重建后把焦点还给新输入框，避免刷新打断输入或误把草稿当作已发送消息。 *)
  let keep_chat_focus =
    match !chat_input_ref with
    | Some inp -> Input_field.is_active inp && Input_field.any_active ()
    | None -> false
  in
  if keep_chat_focus then Input_field.clear_active ~submit:false ();
  chat_input_ref := None;
  (try Right_sidebar.refresh () with _ -> ());
  if keep_chat_focus then
    match !chat_input_ref with
    | Some inp ->
        (try
           Bogue.Sync.push (fun () -> (try Input_field.focus inp with _ -> ()))
         with _ -> ())
    | None -> ()

let close_old_session () =
  Classroom_voice.stop_all ();
  (match !session_ref with
   | Some old -> Classroom_session.close_session old
   | None -> ());
  session_ref := None

let install_session (_ctx : gui_context) (t : Classroom_session.t) : unit =
  close_old_session ();
  session_ref := Some t;
  chat_draft_ref := "";
  teacher_quiz_ref := None;
  last_version_ref := -1;
  last_voice_sig_ref := "";
  last_quiz_dialog_id := None;
  teacher_pub_sig_ref := "";
  last_remote_sig_ref := "";
  follow_jump_ref := false;
  (try !apply_layout_mode_ref Classroom with _ -> ());
  (try !select_right_tab_ref "Classroom:classroom" with _ -> ());
  refresh_ui ()

let start_teacher_session (ctx : gui_context) ~(name : string) ~(port : int) :
    (unit, string) result =
  let book = current_book_info ctx in
  match Classroom_session.create_teacher ~name ~port ~book with
  | Error msg -> Error msg
  | Ok t ->
      install_session ctx t;
      publish_teacher_now ctx t ~force:true;
      Ok ()

let start_teacher_relay_session (ctx : gui_context) ~(name : string)
    ~(relay_url : string) : (unit, string) result =
  let book = current_book_info ctx in
  match Classroom_session.create_teacher_relay ~name ~relay_url ~book with
  | Error msg -> Error msg
  | Ok t ->
      install_session ctx t;
      publish_teacher_now ctx t ~force:true;
      Ok ()

let start_student_session (ctx : gui_context) ~(name : string)
    ~(host : string) ~(port : int) ~(room : string) : (unit, string) result =
  let book = current_book_info ctx in
  match Classroom_session.join_student ~name ~host ~port ~room ~book with
  | Error msg -> Error msg
  | Ok t ->
      install_session ctx t;
      Ok ()

let start_student_relay_session (ctx : gui_context) ~(name : string)
    ~(url : string) ~(room : string) : (unit, string) result =
  let book = current_book_info ctx in
  match Classroom_session.join_student_relay ~name ~url ~room ~book with
  | Error msg -> Error msg
  | Ok t ->
      install_session ctx t;
      Ok ()

let leave_classroom () =
  Classroom_voice.stop_all ();
  (match !session_ref with
   | Some t -> Classroom_session.leave_session t
   | None -> ());
  session_ref := None;
  chat_draft_ref := "";
  teacher_quiz_ref := None;
  last_quiz_dialog_id := None;
  follow_jump_ref := false;
  teacher_pub_sig_ref := "";
  last_remote_sig_ref := "";
  last_voice_sig_ref := "";
  clear_classroom_highlights ();
  (try !apply_layout_mode_ref Reading with _ -> ());
  refresh_ui ()

(* ── 实时语音弹窗与麦克风开关 ── *)

let show_mic_notice_dialog (on_confirm : unit -> unit) : unit =
  let open Bogue in
  let c = dialog_colors () in
  let w = 460 in
  let content_w = w - 40 in
  let label_w = content_w - 24 in
  let title =
    Layout.resident ~w:label_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "classroom.voice"))
  in
  let notice_rooms =
    wrapped_label_rooms ~w:label_w ~size:12 ~line_h:19
      ~fg:c.dc_text (Locale.tr "classroom.voice_mic_notice")
  in
  let cancel_label = Locale.tr "font.cancel" in
  let cancel_w = dialog_button_width ~min_w:88 cancel_label in
  let cancel_btn =
    make_dialog_button ~w:cancel_w ~h:30 ~text:cancel_label ~primary:false
      ~action:(fun () -> close_modal ())
  in
  let confirm_label = Locale.tr "classroom.voice_mic_on" in
  let confirm_w = dialog_button_width ~min_w:130 confirm_label in
  let confirm_btn =
    make_dialog_button ~w:confirm_w ~h:30 ~text:confirm_label ~primary:true
      ~action:(fun () ->
        save_setting "classroom_mic_notice_ack" "1";
        close_modal ();
        on_confirm ())
  in
  let footer =
    Layout.flat ~name:"classroom_voice_notice_footer" ~sep:8 ~margins:0
      (Layout.empty
         ~w:(max 0 (content_w - confirm_w - cancel_w - 8)) ~h:30 ()
       :: [confirm_btn; cancel_btn])
  in
  let popup =
    Layout.tower ~name:"classroom_voice_notice_popup" ~sep:10 ~hmargin:20
      ~vmargin:16 ~align:Draw.Min
      ~background:(dialog_card_background c)
      ([title; dialog_separator ~w:label_w ~color:c.dc_line]
       @ notice_rooms @ [footer])
  in
  show_modal popup

let confirm_mic_notice (on_confirm : unit -> unit) : unit =
  match load_setting "classroom_mic_notice_ack" with
  | Some "1" -> on_confirm ()
  | _ -> show_mic_notice_dialog on_confirm

let show_voice_error (msg : string) : unit =
  show_info_dialog (Locale.tr "classroom.voice_device_error" ^ ": " ^ msg)

let toggle_voice_mic (t : Classroom_session.t) ~(teacher : bool)
    ~(enable : bool) : unit =
  if not enable then begin
    ignore (Classroom_voice.set_mic t false);
    if teacher then ignore (Classroom_session.set_teacher_muted t true);
    refresh_ui ()
  end else
    confirm_mic_notice (fun () ->
      if teacher then begin
        if Classroom_session.set_teacher_muted t false then
          match Classroom_voice.set_mic t true with
          | Ok () -> refresh_ui ()
          | Error msg ->
              ignore (Classroom_session.set_teacher_muted t true);
              refresh_ui ();
              show_voice_error msg
        else begin
          refresh_ui ();
          show_voice_error "microphone is not allowed"
        end
      end else
        match Classroom_voice.set_mic t true with
        | Ok () -> refresh_ui ()
        | Error msg ->
            refresh_ui ();
            show_voice_error msg)

(* ── 输入弹窗（创建 / 加入课堂） ── *)

let make_input_row ?(prompt = "") c ~width ~initial ~max_chars ~on_change =
  let open Bogue in
  let inp =
    Input_field.create ~font_size:13 ~width ~height:30 ~prompt
      ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text
      ~prompt_rgb:c.dc_muted ~border_rgb:c.dc_input_border
      ~max_chars ~on_change initial
  in
  let room =
    match Input_field.layout inp with
    | Some r -> r
    | None -> Layout.empty ~w:width ~h:30 ()
  in
  (inp, room)

let label_rooms c ~w text =
  if String.trim text = "" then []
  else wrapped_label_rooms ~w ~size:12 ~line_h:18 ~fg:c.dc_text text

let pack_rows ~(max_w : int) ~(gap : int)
    (items : (int * Bogue.Layout.t) list) : Bogue.Layout.t list list =
  let rec loop (cur_w : int) (cur_rev : Bogue.Layout.t list)
      (rows : Bogue.Layout.t list list)
      (items : (int * Bogue.Layout.t) list) : Bogue.Layout.t list list =
    match items with
    | [] ->
        let rows = if cur_rev = [] then rows else List.rev cur_rev :: rows in
        List.rev rows
    | (w, x) :: rest ->
        if cur_rev <> [] && cur_w + gap + w > max_w then
          loop w [x] (List.rev cur_rev :: rows) rest
        else
          let cur_w' = if cur_rev = [] then w else cur_w + gap + w in
          loop cur_w' (x :: cur_rev) rows rest
  in
  loop 0 [] [] items

(** 中继节点预设按钮行：点击把预设 URL 填入输入框，仍可手动编辑。
    预设来自设置 classroom_relay_presets / 环境变量 LABB_RELAY_PRESETS / assets/relay_presets.json。 *)
let relay_preset_buttons (c : dialog_colors) ~(label_w : int)
    ~(on_pick : Relay_presets.preset -> unit) : Bogue.Layout.t list =
  let presets =
    Relay_presets.load ~override:(load_setting "classroom_relay_presets") ()
  in
  if presets = [] then []
  else begin
    let open Bogue in
    let items =
      List.map (fun (p : Relay_presets.preset) ->
        let text = p.Relay_presets.rp_label in
        let bw = min label_w (max 80 (dialog_button_width ~min_w:80 text)) in
        (bw, make_dialog_button ~w:bw ~h:26 ~text ~primary:false
           ~action:(fun () -> on_pick p))
      ) presets
    in
    let rows =
      pack_rows ~max_w:label_w ~gap:6 items
      |> List.map (fun row ->
           let flat =
             Layout.flat ~name:"classroom_relay_presets_row" ~sep:6
               ~margins:0 ~align:Draw.Min row
           in
           Layout.disable_resize flat;
           flat)
    in
    let heading =
      Layout.resident ~w:label_w ~h:18
        (Widget.label ~size:11 ~align:Draw.Min
           ~fg:(Draw.opaque (Ui_colors.rgb_mix c.dc_text c.dc_card 0.55))
           (Locale.tr "classroom.relay_presets"))
    in
    heading :: rows
  end

let show_create_dialog () =
  let open Bogue in
  let c = dialog_colors () in
  let w = 460 in
  let content_w = w - 40 in
  let label_w = content_w - 24 in
  let name_default = Option.value ~default:"" (load_setting "classroom_name") in
  let port_default = Option.value ~default:"8765" (load_setting "classroom_port") in
  let relay_default =
    Option.value ~default:"" (load_setting "classroom_relay_url")
  in
  let ca_default =
    Option.value ~default:"" (load_setting "tls_ca_file")
  in
  let name_ref = ref name_default in
  let port_ref = ref port_default in
  let relay_ref = ref relay_default in
  let ca_ref = ref ca_default in
  let title =
    Layout.resident ~w:label_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "classroom.create"))
  in
  let name_inp, name_room =
    make_input_row c ~width:label_w ~initial:name_default ~max_chars:60
      ~on_change:(fun i -> name_ref := Input_field.get_text i)
  in
  let _port_inp, port_room =
    make_input_row c ~width:label_w ~initial:port_default ~max_chars:6
      ~on_change:(fun i -> port_ref := Input_field.get_text i)
  in
  let relay_inp, relay_room =
    make_input_row c ~width:label_w ~initial:relay_default ~max_chars:240
      ~on_change:(fun i -> relay_ref := Input_field.get_text i)
  in
  let relay_preset_rooms =
    relay_preset_buttons c ~label_w
      ~on_pick:(fun (p : Relay_presets.preset) ->
        relay_ref := p.rp_url;
        Input_field.set_text relay_inp p.rp_url)
  in
  let relay_hint_rooms =
    wrapped_label_rooms ~w:label_w ~size:11 ~line_h:16
      ~fg:(Ui_colors.rgb_mix c.dc_text c.dc_card 0.55)
      (Locale.tr "classroom.relay_hint")
  in
  let _ca_inp, ca_room =
    make_input_row c ~width:label_w ~initial:ca_default ~max_chars:400
      ~on_change:(fun i -> ca_ref := Input_field.get_text i)
  in
  let ca_hint_rooms =
    wrapped_label_rooms ~w:label_w ~size:11 ~line_h:16
      ~fg:(Ui_colors.rgb_mix c.dc_text c.dc_card 0.55)
      (Locale.tr "classroom.ca_file_hint")
  in
  let error_lbl =
    Widget.label ~size:11 ~align:Draw.Min ~fg:(Draw.opaque c.dc_accent) ""
  in
  let error_room = Layout.resident ~w:label_w ~h:18 error_lbl in
  let set_error msg =
    Widget.set_text error_lbl msg;
    Widget.update error_lbl
  in
  let cancel_label = Locale.tr "font.cancel" in
  let cancel_w = dialog_button_width ~min_w:88 cancel_label in
  let cancel_btn =
    make_dialog_button ~w:cancel_w ~h:30 ~text:cancel_label ~primary:false
      ~action:(fun () -> close_modal ())
  in
  let create_label = Locale.tr "classroom.create" in
  let create_w = dialog_button_width ~min_w:130 create_label in
  let create_btn =
    make_dialog_button ~w:create_w ~h:30 ~text:create_label ~primary:true
      ~action:(fun () ->
        let name = String.trim !name_ref in
        let relay_url = String.trim !relay_ref in
        let ca_file = String.trim !ca_ref in
        let port_opt =
          int_of_string_opt (String.trim !port_ref)
        in
        match !context_ref with
        | None -> ()
        | Some ctx ->
            if name = "" then set_error (Locale.tr "classroom.name")
            else
              (match apply_custom_ca_setting ca_file with
               | Error _ ->
                   set_error (Locale.tr "classroom.ca_file_invalid")
               | Ok () ->
                   if relay_url <> "" then
                     (match start_teacher_relay_session ctx ~name ~relay_url with
                      | Ok () ->
                          save_setting "classroom_name" name;
                          save_setting "classroom_relay_url" relay_url;
                          save_setting "tls_ca_file" ca_file;
                          close_modal ()
                      | Error _ ->
                          set_error (Locale.tr "classroom.relay_invalid"))
                   else
                     (match port_opt with
                      | None -> set_error (Locale.tr "classroom.port")
                      | Some p when p <= 0 || p > 65535 ->
                          set_error (Locale.tr "classroom.port")
                      | Some p ->
                          (match start_teacher_session ctx ~name ~port:p with
                           | Ok () ->
                               save_setting "classroom_name" name;
                               save_setting "classroom_port" (string_of_int p);
                               save_setting "classroom_relay_url" "";
                               save_setting "tls_ca_file" ca_file;
                               close_modal ()
                           | Error msg -> set_error msg))))
  in
  let footer =
    Layout.flat ~name:"classroom_create_footer" ~sep:8 ~margins:0
      (Layout.empty ~w:(max 0 (content_w - create_w - cancel_w - 8)) ~h:30 ()
       :: [create_btn; cancel_btn])
  in
  let popup =
    Layout.tower ~name:"classroom_create_popup" ~sep:8 ~hmargin:20 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c)
      ([title; dialog_separator ~w:label_w ~color:c.dc_line]
       @ label_rooms c ~w:label_w (Locale.tr "classroom.name")
       @ [name_room]
       @ label_rooms c ~w:label_w (Locale.tr "classroom.port")
       @ [port_room]
       @ label_rooms c ~w:label_w (Locale.tr "classroom.relay_url")
       @ [relay_room]
       @ relay_preset_rooms
       @ relay_hint_rooms
       @ label_rooms c ~w:label_w (Locale.tr "classroom.ca_file")
       @ [ca_room]
       @ ca_hint_rooms
       @ [error_room; footer])
  in
  show_modal popup;
  Sync.push (fun () -> (try Input_field.focus name_inp with _ -> ()))

let parse_host_port (s : string) : (string * int, string) result =
  let s = String.trim s in
  match String.rindex_opt s ':' with
  | None -> Error "address"
  | Some i ->
      let host = String.trim (String.sub s 0 i) in
      let port_s =
        String.trim (String.sub s (i + 1) (String.length s - i - 1))
      in
      if host = "" then Error "address"
      else
        match int_of_string_opt port_s with
        | Some p when p > 0 && p <= 65535 -> Ok (host, p)
        | _ -> Error "address"

type join_target =
  | Join_lan of string * int
  | Join_relay of string

let parse_join_target (s : string) : (join_target, string) result =
  let s = String.trim s in
  let lower = String.lowercase_ascii s in
  let has_prefix p =
    String.length lower >= String.length p
    && String.sub lower 0 (String.length p) = p
  in
  if has_prefix "ws://" || has_prefix "wss://" then
    Ok (Join_relay s)
  else
    match parse_host_port s with
    | Ok (host, port) -> Ok (Join_lan (host, port))
    | Error _ -> Error "address"

let show_join_dialog () =
  let open Bogue in
  let c = dialog_colors () in
  let w = 460 in
  let content_w = w - 40 in
  let label_w = content_w - 24 in
  let name_default = Option.value ~default:"" (load_setting "classroom_name") in
  let addr_default =
    Option.value ~default:"127.0.0.1:8765" (load_setting "classroom_address")
  in
  let room_default = "" in
  let ca_default =
    Option.value ~default:"" (load_setting "tls_ca_file")
  in
  let name_ref = ref name_default in
  let addr_ref = ref addr_default in
  let room_ref = ref room_default in
  let ca_ref = ref ca_default in
  let title =
    Layout.resident ~w:label_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "classroom.join"))
  in
  let name_inp, name_room =
    make_input_row c ~width:label_w ~initial:name_default ~max_chars:60
      ~on_change:(fun i -> name_ref := Input_field.get_text i)
  in
  let addr_inp, addr_room =
    make_input_row c ~width:label_w ~initial:addr_default ~max_chars:120
      ~on_change:(fun i -> addr_ref := Input_field.get_text i)
  in
  let addr_preset_rooms =
    relay_preset_buttons c ~label_w
      ~on_pick:(fun (p : Relay_presets.preset) ->
        addr_ref := p.rp_url;
        Input_field.set_text addr_inp p.rp_url)
  in
  let _room_inp, room_room =
    make_input_row c ~width:label_w ~initial:room_default ~max_chars:12
      ~on_change:(fun i -> room_ref := Input_field.get_text i)
  in
  let address_hint_rooms =
    wrapped_label_rooms ~w:label_w ~size:11 ~line_h:16
      ~fg:(Ui_colors.rgb_mix c.dc_text c.dc_card 0.55)
      (Locale.tr "classroom.address_hint")
  in
  let _ca_inp, ca_room =
    make_input_row c ~width:label_w ~initial:ca_default ~max_chars:400
      ~on_change:(fun i -> ca_ref := Input_field.get_text i)
  in
  let ca_hint_rooms =
    wrapped_label_rooms ~w:label_w ~size:11 ~line_h:16
      ~fg:(Ui_colors.rgb_mix c.dc_text c.dc_card 0.55)
      (Locale.tr "classroom.ca_file_hint")
  in
  let error_lbl =
    Widget.label ~size:11 ~align:Draw.Min ~fg:(Draw.opaque c.dc_accent) ""
  in
  let error_room = Layout.resident ~w:label_w ~h:18 error_lbl in
  let set_error msg =
    Widget.set_text error_lbl msg;
    Widget.update error_lbl
  in
  let cancel_label = Locale.tr "font.cancel" in
  let cancel_w = dialog_button_width ~min_w:88 cancel_label in
  let cancel_btn =
    make_dialog_button ~w:cancel_w ~h:30 ~text:cancel_label ~primary:false
      ~action:(fun () -> close_modal ())
  in
  let join_label = Locale.tr "classroom.join" in
  let join_w = dialog_button_width ~min_w:130 join_label in
  let join_btn =
    make_dialog_button ~w:join_w ~h:30 ~text:join_label ~primary:true
      ~action:(fun () ->
        let name = String.trim !name_ref in
        let room = normalize_room_code !room_ref in
        let ca_file = String.trim !ca_ref in
        match !context_ref with
        | None -> ()
        | Some ctx ->
            if name = "" then set_error (Locale.tr "classroom.name")
            else
              (match parse_join_target !addr_ref with
               | Error _ -> set_error (Locale.tr "classroom.address")
               | Ok target ->
                   if not (room_code_valid room) then
                     set_error (Locale.tr "classroom.room_code")
                   else
                     (match apply_custom_ca_setting ca_file with
                      | Error _ ->
                          set_error (Locale.tr "classroom.ca_file_invalid")
                      | Ok () ->
                          let started =
                            match target with
                            | Join_lan (host, port) ->
                                start_student_session ctx ~name ~host
                                  ~port ~room
                            | Join_relay url ->
                                start_student_relay_session ctx ~name
                                  ~url ~room
                          in
                          (match started with
                           | Ok () ->
                               save_setting "classroom_name" name;
                               save_setting "classroom_address"
                                 (String.trim !addr_ref);
                               save_setting "tls_ca_file" ca_file;
                               close_modal ()
                           | Error msg -> set_error msg))))
  in
  let footer =
    Layout.flat ~name:"classroom_join_footer" ~sep:8 ~margins:0
      (Layout.empty ~w:(max 0 (content_w - join_w - cancel_w - 8)) ~h:30 ()
       :: [join_btn; cancel_btn])
  in
  let popup =
    Layout.tower ~name:"classroom_join_popup" ~sep:8 ~hmargin:20 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c)
      ([title; dialog_separator ~w:label_w ~color:c.dc_line]
       @ label_rooms c ~w:label_w (Locale.tr "classroom.name")
       @ [name_room]
       @ label_rooms c ~w:label_w (Locale.tr "classroom.address")
       @ [addr_room]
       @ addr_preset_rooms
       @ address_hint_rooms
       @ label_rooms c ~w:label_w (Locale.tr "classroom.room_code")
       @ [room_room]
       @ label_rooms c ~w:label_w (Locale.tr "classroom.ca_file")
       @ [ca_room]
       @ ca_hint_rooms
       @ [error_room; footer])
  in
  show_modal popup;
  Sync.push (fun () -> (try Input_field.focus name_inp with _ -> ()))

(* ── 版权与合规入口 ── *)

let legal_site_base = "https://javeetian.github.io/learningabook/"
let copyright_report_url = "https://github.com/javeetian/learningabook/issues"

let terms_url () =
  if Locale.is_chinese () then legal_site_base ^ "terms-of-service-zh.html"
  else legal_site_base ^ "terms-of-service.html"

let privacy_url () =
  if Locale.is_chinese () then legal_site_base ^ "privacy-policy-zh.html"
  else legal_site_base ^ "privacy-policy.html"

let open_legal_url url = ignore (App_chrome.open_external_url url)

let show_compliance_dialog () =
  let open Bogue in
  let c = dialog_colors () in
  let w = 540 in
  let content_w = w - 40 in
  let label_w = content_w - 24 in
  let title =
    Layout.resident ~w:label_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "classroom.compliance"))
  in
  let notice_rooms =
    wrapped_label_rooms ~w:label_w ~size:12 ~line_h:18
      ~fg:c.dc_text (Locale.tr "classroom.compliance_notice")
  in
  let link_button text action =
    let bw = min label_w (max 96 (dialog_button_width ~min_w:96 text)) in
    (bw, make_dialog_button ~w:bw ~h:30 ~text ~primary:false ~action)
  in
  let link_items = [
    link_button (Locale.tr "classroom.compliance_terms")
      (fun () -> open_legal_url (terms_url ()));
    link_button (Locale.tr "classroom.compliance_privacy")
      (fun () -> open_legal_url (privacy_url ()));
    link_button (Locale.tr "classroom.compliance_report")
      (fun () -> open_legal_url copyright_report_url);
  ] in
  let link_rows =
    pack_rows ~max_w:label_w ~gap:8 link_items
    |> List.map (fun row ->
         Layout.flat ~name:"classroom_compliance_links" ~sep:8 ~margins:0
           ~align:Draw.Min row)
  in
  let close_label = Locale.tr "classroom.close" in
  let close_w = dialog_button_width ~min_w:96 close_label in
  let close_btn =
    make_dialog_button ~w:close_w ~h:30 ~text:close_label ~primary:true
      ~action:(fun () -> close_modal ())
  in
  let close_row =
    Layout.flat ~name:"classroom_compliance_close" ~sep:8 ~margins:0 [
      Layout.empty ~w:(max 0 (label_w - close_w)) ~h:30 ();
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"classroom_compliance_popup" ~sep:10 ~hmargin:20 ~vmargin:16
      ~align:Draw.Min ~background:(dialog_card_background c)
      ([title; dialog_separator ~w:label_w ~color:c.dc_line]
       @ notice_rooms @ link_rows @ [close_row])
  in
  show_modal popup

let show_entry_dialog () =
  let open Bogue in
  let c = dialog_colors () in
  let w = 480 in
  let content_w = w - 40 in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "classroom.title"))
  in
  let notice_rooms =
    wrapped_label_rooms ~w:content_w ~size:11 ~line_h:16
      ~fg:(Ui_colors.rgb_mix c.dc_text c.dc_card 0.45)
      (Locale.tr "classroom.compliance_notice")
  in
  let create_label = Locale.tr "classroom.create" in
  let join_label = Locale.tr "classroom.join" in
  let cancel_label = Locale.tr "font.cancel" in
  let bw1 = dialog_button_width ~min_w:130 create_label in
  let bw2 = dialog_button_width ~min_w:130 join_label in
  let bw3 = dialog_button_width ~min_w:88 cancel_label in
  let create_btn =
    make_dialog_button ~w:bw1 ~h:32 ~text:create_label ~primary:true
      ~action:(fun () -> close_modal (); show_create_dialog ())
  in
  let join_btn =
    make_dialog_button ~w:bw2 ~h:32 ~text:join_label ~primary:false
      ~action:(fun () -> close_modal (); show_join_dialog ())
  in
  let cancel_btn =
    make_dialog_button ~w:bw3 ~h:32 ~text:cancel_label ~primary:false
      ~action:(fun () -> close_modal ())
  in
  let buttons_w = bw1 + bw2 + bw3 + 16 in
  let footer =
    Layout.flat ~name:"classroom_entry_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(max 0 (content_w - buttons_w)) ~h:32 ();
      create_btn;
      join_btn;
      cancel_btn;
    ]
  in
  let compliance_label = Locale.tr "classroom.compliance" in
  let cbw = min content_w (max 140 (dialog_button_width ~min_w:140 compliance_label)) in
  let compliance_btn =
    make_dialog_button ~w:cbw ~h:30 ~text:compliance_label ~primary:false
      ~action:(fun () -> close_modal (); show_compliance_dialog ())
  in
  let compliance_row =
    Layout.flat ~name:"classroom_entry_compliance_row" ~sep:8 ~margins:0 [
      Layout.empty ~w:(max 0 (content_w - cbw)) ~h:30 ();
      compliance_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"classroom_entry_popup" ~sep:10 ~hmargin:20 ~vmargin:16
      ~align:Draw.Min ~background:(dialog_card_background c)
      ([title; dialog_separator ~w:content_w ~color:c.dc_line]
       @ notice_rooms @ [footer; compliance_row])
  in
  show_modal popup

(* ── 测验弹窗 ── *)

let make_choice_button ~c ~label_w ~selected ~text ~on_click =
  let open Bogue in
  let opt_bg = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.14 in
  let opt_hover = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.24 in
  let opt_on = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.34 in
  let opt_line = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.42 in
  let lbl =
    Label.create ~size:12 ~align:Draw.Center
      ~fg:(Draw.opaque c.dc_text) text
  in
  let tw, _ = Label.size lbl in
  let bw = min label_w (max 60 (tw + 24)) in
  let btn =
    Widget.button ~kind:Button.Switch ~label:lbl ~state:selected
      ~bg_on:(Style.opaque_bg opt_on)
      ~bg_off:(Style.opaque_bg opt_bg)
      ~bg_over:(Some (Style.opaque_bg opt_hover))
      ~border_color:(Draw.opaque opt_line)
      ~action:(fun _ -> on_click ())
      text
  in
  (bw, Layout.resident ~w:bw ~h:26 btn, btn)

let build_choice_grid ~c ~label_w ~options ~is_selected ~on_pick =
  let open Bogue in
  let widgets : (int * Widget.t) list ref = ref [] in
  let built =
    List.mapi (fun oi (text : string) ->
      let bw, room, btn =
        make_choice_button ~c ~label_w ~selected:(is_selected oi) ~text
          ~on_click:(fun () ->
            on_pick oi;
            List.iter (fun (idx, w) ->
              (try Widget.set_state w (is_selected idx) with _ -> ());
              (try Widget.update w with _ -> ())
            ) !widgets)
      in
      widgets := (oi, btn) :: !widgets;
      (bw, room)
    ) options
  in
  let rows =
    pack_rows ~max_w:label_w ~gap:6 built
    |> List.map (fun row ->
         let flat =
           Layout.flat ~name:"classroom_choice_option_row" ~sep:6
             ~margins:0 ~align:Draw.Min row
         in
         Layout.disable_resize flat;
         flat)
  in
  Layout.tower ~name:"classroom_choice_option_grid" ~sep:4 ~margins:0
    ~align:Draw.Min rows

let show_quiz_result_dialog (q : quiz) (results : bool list) (score : int) =
  let open Bogue in
  let c = dialog_colors () in
  let w = 520 in
  let content_w = w - 40 in
  let label_w = content_w - 24 in
  let title =
    Layout.resident ~w:label_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) q.quiz_title)
  in
  let score_text =
    Printf.sprintf "%d / %d" score (List.length q.quiz_questions)
  in
  let score_rooms =
    wrapped_label_rooms ~w:label_w ~size:14 ~line_h:22
      ~fg:c.dc_accent score_text
  in
  let rows =
    List.mapi (fun i (question : question) ->
      let ok = match List.nth_opt results i with Some b -> b | None -> false in
      let prefix = if ok then "[OK] " else "[X] " in
      let text = prefix ^ Printf.sprintf "%d. %s" (i + 1) question.q_prompt in
      wrapped_label_rooms ~w:label_w ~size:12 ~line_h:18
        ~fg:(if ok then c.dc_text else c.dc_muted) text
    ) q.quiz_questions
    |> List.concat
  in
  let content =
    Layout.tower ~name:"classroom_quiz_result_content" ~sep:4 ~margins:0
      ~align:Draw.Min rows
  in
  let content_room =
    if List.length rows > 18 then
      Layout.make_clip ~w:content_w ~h:360 ~scrollbar:true content
    else content
  in
  let close_label = Locale.tr "font.close" in
  let close_w = dialog_button_width ~min_w:96 close_label in
  let close_btn =
    make_dialog_button ~w:close_w ~h:30 ~text:close_label ~primary:true
      ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"classroom_quiz_result_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(max 0 (content_w - close_w)) ~h:30 ();
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"classroom_quiz_result_popup" ~sep:8 ~hmargin:20 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c)
      ([title; dialog_separator ~w:label_w ~color:c.dc_line]
       @ score_rooms @ [content_room; footer])
  in
  show_modal popup

let show_quiz_stats_dialog (q_title : string)
    (stats : Classroom_session.stats_record) =
  let open Bogue in
  let c = dialog_colors () in
  let w = 560 in
  let content_w = w - 40 in
  let label_w = content_w - 24 in
  let title =
    Layout.resident ~w:label_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "classroom.view_stats"))
  in
  let summary =
    q_title ^ "  ·  "
    ^ string_of_int stats.Classroom_session.st_submissions ^ "/"
    ^ string_of_int stats.Classroom_session.st_total_students
    ^ "  ·  Ø "
    ^ Printf.sprintf "%.1f" stats.Classroom_session.st_average
  in
  let summary_rooms =
    wrapped_label_rooms ~w:label_w ~size:12 ~line_h:18
      ~fg:c.dc_accent summary
  in
  let question_rooms =
    List.concat (List.map (fun (qs : question_stat) ->
      let prompt =
        wrapped_label_rooms ~w:label_w ~size:12 ~line_h:18
          ~fg:c.dc_text qs.qs_prompt
      in
      let counts =
        match qs.qs_option_counts with
        | None -> ""
        | Some xs ->
            "  " ^
            (String.concat "  "
               (List.mapi (fun i n ->
                    Printf.sprintf "%c:%d"
                      (Char.chr (Char.code 'A' + (i mod 26))) n) xs))
      in
      let stat_line =
        Printf.sprintf "%d/%d%s" qs.qs_correct qs.qs_answered counts
      in
      let stat_rooms =
        wrapped_label_rooms ~w:label_w ~size:11 ~line_h:16
          ~fg:c.dc_muted stat_line
      in
      prompt @ stat_rooms
    ) stats.Classroom_session.st_per_question)
  in
  let content =
    Layout.tower ~name:"classroom_quiz_stats_content" ~sep:3 ~margins:0
      ~align:Draw.Min question_rooms
  in
  let content_room =
    if List.length question_rooms > 18 then
      Layout.make_clip ~w:content_w ~h:360 ~scrollbar:true content
    else content
  in
  let close_label = Locale.tr "font.close" in
  let close_w = dialog_button_width ~min_w:96 close_label in
  let close_btn =
    make_dialog_button ~w:close_w ~h:30 ~text:close_label ~primary:true
      ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"classroom_quiz_stats_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(max 0 (content_w - close_w)) ~h:30 ();
      close_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"classroom_quiz_stats_popup" ~sep:8 ~hmargin:20 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c)
      ([title; dialog_separator ~w:label_w ~color:c.dc_line]
       @ summary_rooms @ [content_room; footer])
  in
  show_modal popup

let show_quiz_answer_dialog (t : Classroom_session.t) (q : quiz) =
  let open Bogue in
  let c = dialog_colors () in
  let w = 560 in
  let content_w = w - 40 in
  let label_w = content_w - 24 in
  let questions = Array.of_list q.quiz_questions in
  let nq = Array.length questions in
  let answers : answer option array = Array.make nq None in
  let submitted = ref false in
  let closed = ref false in
  let timer_ref : Timeout.t option ref = ref None in
  let cancel_timer () =
    (match !timer_ref with
     | Some tm -> (try Timeout.cancel tm with _ -> ()); timer_ref := None
     | None -> ())
  in
  let question_rooms =
    List.concat (List.mapi (fun i (question : question) ->
      let prompt_rooms =
        wrapped_label_rooms ~w:label_w ~size:13 ~line_h:19
          ~fg:c.dc_text
          (Printf.sprintf "%d. %s" (i + 1) question.q_prompt)
      in
      let body_rooms =
        match question.q_kind with
        | Q_single ->
            let options =
              List.mapi (fun oi opt ->
                Printf.sprintf "%c. %s" (Char.chr (Char.code 'A' + oi)) opt)
                question.q_options
            in
            let selected_idx () =
              match answers.(i) with
              | Some (A_single k) -> Some k
              | _ -> None
            in
            let grid =
              build_choice_grid ~c ~label_w ~options
                ~is_selected:(fun oi -> selected_idx () = Some oi)
                ~on_pick:(fun oi -> answers.(i) <- Some (A_single oi))
            in
            [grid]
        | Q_multiple ->
            let options =
              List.mapi (fun oi opt ->
                Printf.sprintf "%c. %s" (Char.chr (Char.code 'A' + oi)) opt)
                question.q_options
            in
            let selected () =
              match answers.(i) with
              | Some (A_multiple xs) -> xs
              | _ -> []
            in
            let grid =
              build_choice_grid ~c ~label_w ~options
                ~is_selected:(fun oi -> List.mem oi (selected ()))
                ~on_pick:(fun oi ->
                  let cur = selected () in
                  let next =
                    if List.mem oi cur then List.filter ((<>) oi) cur
                    else cur @ [oi]
                  in
                  answers.(i) <-
                    (if next = [] then None else Some (A_multiple next)))
            in
            [grid]
        | Q_truefalse ->
            let grid =
              build_choice_grid ~c ~label_w ~options:["Yes"; "No"]
                ~is_selected:(fun oi ->
                  match answers.(i) with
                  | Some (A_truefalse b) -> (if oi = 0 then b else not b)
                  | _ -> false)
                ~on_pick:(fun oi -> answers.(i) <- Some (A_truefalse (oi = 0)))
            in
            [grid]
        | Q_fill ->
            let initial =
              match answers.(i) with
              | Some (A_fill s) -> s
              | _ -> ""
            in
            let inp =
              Input_field.create ~font_size:13 ~width:label_w ~height:30
                ~prompt:"..." ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text
                ~prompt_rgb:c.dc_muted ~border_rgb:c.dc_input_border
                ~max_chars:200
                ~on_change:(fun inp ->
                  let s = Input_field.get_text inp in
                  answers.(i) <-
                    (if String.trim s = "" then None else Some (A_fill s)))
                initial
            in
            let room =
              match Input_field.layout inp with
              | Some r -> r
              | None -> Layout.empty ~w:label_w ~h:30 ()
            in
            [room]
        | Q_numeric ->
            let initial =
              match answers.(i) with
              | Some (A_numeric f) -> Printf.sprintf "%g" f
              | _ -> ""
            in
            let inp =
              Input_field.create ~font_size:13 ~width:label_w ~height:30
                ~prompt:"0.0" ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text
                ~prompt_rgb:c.dc_muted ~border_rgb:c.dc_input_border
                ~max_chars:64
                ~on_change:(fun inp ->
                  let s = String.trim (Input_field.get_text inp) in
                  if s = "" then answers.(i) <- None
                  else
                    match float_of_string_opt s with
                    | Some f -> answers.(i) <- Some (A_numeric f)
                    | None -> answers.(i) <- None)
                initial
            in
            let room =
              match Input_field.layout inp with
              | Some r -> r
              | None -> Layout.empty ~w:label_w ~h:30 ()
            in
            [room]
        | Q_match ->
            let items = question.q_items in
            let n_items = List.length items in
            let sel : int option array = Array.make n_items None in
            let sync () =
              if n_items > 0
                 && Array.for_all (fun x -> x <> None) sel
              then
                answers.(i) <-
                  Some (A_match
                    (Array.to_list
                       (Array.map
                          (function Some x -> x | None -> -1) sel)))
              else answers.(i) <- None
            in
            let hint_rooms =
              wrapped_label_rooms ~w:label_w ~size:11 ~line_h:16
                ~fg:c.dc_muted (Locale.tr "classroom.q_match")
            in
            let options =
              List.mapi (fun oi opt ->
                Printf.sprintf "%c. %s" (Char.chr (Char.code 'A' + oi)) opt)
                question.q_options
            in
            let item_rooms =
              List.concat (List.mapi (fun ii item ->
                let line =
                  wrapped_label_rooms ~w:label_w ~size:12 ~line_h:18
                    ~fg:c.dc_text
                    (Printf.sprintf "%d. %s" (ii + 1) item)
                in
                let grid =
                  build_choice_grid ~c ~label_w ~options
                    ~is_selected:(fun oi -> sel.(ii) = Some oi)
                    ~on_pick:(fun oi -> sel.(ii) <- Some oi; sync ())
                in
                line @ [grid; Layout.empty ~w:label_w ~h:4 ()]
              ) items)
            in
            hint_rooms @ item_rooms
        | Q_order ->
            let n = List.length question.q_options in
            let selected = ref [] in
            let sync () =
              if n > 0 && List.length !selected = n then
                answers.(i) <- Some (A_order !selected)
              else answers.(i) <- None
            in
            let hint_rooms =
              wrapped_label_rooms ~w:label_w ~size:11 ~line_h:16
                ~fg:c.dc_muted (Locale.tr "classroom.q_order")
            in
            let status_lbl =
              Widget.label ~size:12 ~align:Draw.Min
                ~fg:(Draw.opaque c.dc_muted) "-"
            in
            let update_status () =
              let text =
                if !selected = [] then "-"
                else
                  String.concat "  "
                    (List.mapi (fun k oi ->
                       Printf.sprintf "%d.%c" (k + 1)
                         (Char.chr (Char.code 'A' + (oi mod 26))))
                       !selected)
              in
              Widget.set_text status_lbl text;
              Widget.update status_lbl
            in
            let options =
              List.mapi (fun oi opt ->
                Printf.sprintf "%c. %s" (Char.chr (Char.code 'A' + oi)) opt)
                question.q_options
            in
            let grid =
              build_choice_grid ~c ~label_w ~options
                ~is_selected:(fun oi -> List.mem oi !selected)
                ~on_pick:(fun oi ->
                  let cur = !selected in
                  if List.mem oi cur then
                    selected := List.filter ((<>) oi) cur
                  else if List.length cur < n then
                    selected := cur @ [oi];
                  update_status ();
                  sync ())
            in
            let status_room = Layout.resident ~w:label_w ~h:22 status_lbl in
            hint_rooms @ [grid; status_room]
      in
      let block =
        Layout.tower ~name:"classroom_quiz_question" ~sep:5 ~margins:0
          ~align:Draw.Min (prompt_rooms @ body_rooms)
      in
      if i = nq - 1 then [block]
      else begin
            [block; Layout.empty ~w:label_w ~h:8 ()]
      end
    ) (Array.to_list questions))
  in
  let title =
    Layout.resident ~w:label_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) q.quiz_title)
  in
  let content =
    Layout.tower ~name:"classroom_quiz_answer_content" ~sep:2 ~margins:0
      ~align:Draw.Min question_rooms
  in
  let content_h =
    List.fold_left (fun acc r ->
      acc + (try Layout.height r with _ -> 20) + 2) 0 question_rooms
  in
  let content_room =
    if content_h > 380 || nq > 3 then
      Layout.make_clip ~w:content_w ~h:380 ~scrollbar:true content
    else content
  in
  let time_lbl =
    Widget.label ~size:12 ~align:Draw.Min ~fg:(Draw.opaque c.dc_muted)
      (if q.quiz_time_limit > 0 then
         Printf.sprintf "%ds" q.quiz_time_limit
       else "")
  in
  let time_room = Layout.resident ~w:96 ~h:26 time_lbl in
  let submit_label = Locale.tr "classroom.submit" in
  let submit_w = dialog_button_width ~min_w:96 submit_label in
  let submit_ref = ref (fun () -> ()) in
  let submit_btn =
    make_dialog_button ~w:submit_w ~h:30 ~text:submit_label ~primary:true
      ~action:(fun () -> !submit_ref ())
  in
  let close_label = Locale.tr "font.close" in
  let close_w = dialog_button_width ~min_w:88 close_label in
  let close_btn =
    make_dialog_button ~w:close_w ~h:30 ~text:close_label ~primary:false
      ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"classroom_quiz_answer_footer" ~sep:8 ~margins:0
      (time_room
       :: Layout.empty ~w:(max 0 (content_w - 96 - submit_w - close_w - 16))
            ~h:30 ()
       :: [submit_btn; close_btn])
  in
  let popup =
    Layout.tower ~name:"classroom_quiz_answer_popup" ~sep:8 ~hmargin:20
      ~vmargin:14 ~align:Draw.Min ~background:(dialog_card_background c)
      [title; dialog_separator ~w:label_w ~color:c.dc_line;
       content_room; footer]
  in
  submit_ref := (fun () ->
    if not !submitted && not !closed then begin
      submitted := true;
      cancel_timer ();
      let ans_list = Array.to_list answers in
      let ok = Classroom_session.student_submit_quiz t ans_list in
      close_modal ();
      if ok then begin
        let snap = Classroom_session.snapshot t in
        (match snap.snap_quiz_result with
         | Some (results, score) ->
             show_quiz_result_dialog q results score
         | None -> ());
        refresh_ui ()
      end
    end);
  show_modal ~on_close:(fun () ->
    closed := true; cancel_timer ()) popup;
  if q.quiz_time_limit > 0 then begin
    let deadline = Unix.gettimeofday () +. float_of_int q.quiz_time_limit in
    let rec tick () =
      timer_ref := None;
      if not !closed && not !submitted then begin
        let left =
          max 0 (int_of_float (ceil (deadline -. Unix.gettimeofday ())))
        in
        Widget.set_text time_lbl (Printf.sprintf "%ds" left);
        Widget.update time_lbl;
        if left <= 0 then !submit_ref ()
        else timer_ref := Some (Timeout.add 500 tick)
      end
    in
    timer_ref := Some (Timeout.add 500 tick)
  end

(* ── 投票弹窗 ── *)

let poll_counts_text (p : poll) (st : poll_stat) : string =
  List.mapi (fun i _ ->
    let count = Option.value ~default:0 (List.nth_opt st.pst_counts i) in
    Printf.sprintf "%c:%d"
      (Char.chr (Char.code 'A' + (i mod 26))) count)
    p.poll_options
  |> String.concat "  "

let show_poll_dialog (t : Classroom_session.t) =
  let open Bogue in
  let c = dialog_colors () in
  let w = 480 in
  let content_w = w - 40 in
  let label_w = content_w - 24 in
  let question_ref = ref "" in
  let option_refs = Array.make 6 "" in
  let title =
    Layout.resident ~w:label_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "classroom.start_poll"))
  in
  let _question_inp, question_room =
    make_input_row c ~width:label_w ~initial:"" ~max_chars:200
      ~on_change:(fun i -> question_ref := Input_field.get_text i)
  in
  let option_rooms =
    List.init 6 (fun idx ->
      let letter = Char.chr (Char.code 'A' + idx) in
      let prompt = Printf.sprintf "%c." letter in
      let _inp, room =
        make_input_row ~prompt c ~width:label_w ~initial:"" ~max_chars:200
          ~on_change:(fun i -> option_refs.(idx) <- Input_field.get_text i)
      in
      room)
  in
  let multi_ref = ref false in
  let opt_bg = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.14 in
  let opt_hover = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.24 in
  let opt_on = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.34 in
  let opt_line = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.42 in
  let multi_lbl =
    Label.create ~size:12 ~align:Draw.Center
      ~fg:(Draw.opaque c.dc_text) (Locale.tr "classroom.poll_multi")
  in
  let multi_btn =
    Widget.button ~kind:Button.Switch ~label:multi_lbl ~state:false
      ~bg_on:(Style.opaque_bg opt_on)
      ~bg_off:(Style.opaque_bg opt_bg)
      ~bg_over:(Some (Style.opaque_bg opt_hover))
      ~border_color:(Draw.opaque opt_line)
      ~action:(fun s -> multi_ref := s)
      (Locale.tr "classroom.poll_multi")
  in
  let mtw, _ = Label.size multi_lbl in
  let mbw = min label_w (max 80 (mtw + 28)) in
  let multi_room = Layout.resident ~w:mbw ~h:26 multi_btn in
  let error_lbl =
    Widget.label ~size:11 ~align:Draw.Min ~fg:(Draw.opaque c.dc_accent) ""
  in
  let error_room = Layout.resident ~w:label_w ~h:18 error_lbl in
  let set_error msg =
    Widget.set_text error_lbl msg;
    Widget.update error_lbl
  in
  let cancel_label = Locale.tr "font.cancel" in
  let cancel_w = dialog_button_width ~min_w:88 cancel_label in
  let cancel_btn =
    make_dialog_button ~w:cancel_w ~h:30 ~text:cancel_label ~primary:false
      ~action:(fun () -> close_modal ())
  in
  let start_label = Locale.tr "classroom.start_poll" in
  let start_w = dialog_button_width ~min_w:130 start_label in
  let start_btn =
    make_dialog_button ~w:start_w ~h:30 ~text:start_label ~primary:true
      ~action:(fun () ->
        let question = String.trim !question_ref in
        let options =
          Array.to_list option_refs
          |> List.map String.trim
          |> List.filter (fun s -> s <> "")
        in
        if question = "" || List.length options < 2 then
          set_error (Locale.tr "classroom.poll_invalid")
        else begin
          Classroom_session.teacher_start_poll t {
            poll_id = "";
            poll_question = question;
            poll_options = options;
            poll_multi = !multi_ref;
          };
          close_modal ();
          refresh_ui ()
        end)
  in
  let footer =
    Layout.flat ~name:"classroom_poll_footer" ~sep:8 ~margins:0
      (Layout.empty ~w:(max 0 (content_w - start_w - cancel_w - 8)) ~h:30 ()
       :: [start_btn; cancel_btn])
  in
  let popup =
    Layout.tower ~name:"classroom_poll_popup" ~sep:6 ~hmargin:20 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c)
      ([title; dialog_separator ~w:label_w ~color:c.dc_line]
       @ label_rooms c ~w:label_w (Locale.tr "classroom.poll_question")
       @ [question_room]
       @ label_rooms c ~w:label_w (Locale.tr "classroom.poll_options")
       @ option_rooms
       @ [multi_room; error_room; footer])
  in
  show_modal popup

let show_poll_vote_dialog (t : Classroom_session.t) (p : poll) =
  let open Bogue in
  let c = dialog_colors () in
  let w = 520 in
  let content_w = w - 40 in
  let label_w = content_w - 24 in
  let selected = ref [] in
  let options =
    List.mapi (fun oi opt ->
      Printf.sprintf "%c. %s" (Char.chr (Char.code 'A' + oi)) opt)
      p.poll_options
  in
  let toggle oi =
    if p.poll_multi then begin
      let cur = !selected in
      selected :=
        if List.mem oi cur then List.filter ((<>) oi) cur
        else List.sort compare (oi :: cur)
    end else selected := [oi]
  in
  let grid =
    build_choice_grid ~c ~label_w ~options
      ~is_selected:(fun oi -> List.mem oi !selected)
      ~on_pick:toggle
  in
  let title =
    Layout.resident ~w:label_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "classroom.vote"))
  in
  let question_rooms =
    wrapped_label_rooms ~w:label_w ~size:14 ~line_h:20
      ~fg:c.dc_text p.poll_question
  in
  let error_lbl =
    Widget.label ~size:11 ~align:Draw.Min ~fg:(Draw.opaque c.dc_accent) ""
  in
  let error_room = Layout.resident ~w:label_w ~h:18 error_lbl in
  let set_error msg =
    Widget.set_text error_lbl msg;
    Widget.update error_lbl
  in
  let submit_label = Locale.tr "classroom.vote" in
  let submit_w = dialog_button_width ~min_w:96 submit_label in
  let submit_btn =
    make_dialog_button ~w:submit_w ~h:30 ~text:submit_label ~primary:true
      ~action:(fun () ->
        if !selected = [] then
          set_error (Locale.tr "classroom.poll_select")
        else if Classroom_session.student_vote_poll ~poll_id:p.poll_id t
                  !selected then begin
          close_modal ();
          refresh_ui ()
        end else
          set_error (Locale.tr "classroom.vote_failed"))
  in
  let cancel_label = Locale.tr "font.cancel" in
  let cancel_w = dialog_button_width ~min_w:88 cancel_label in
  let cancel_btn =
    make_dialog_button ~w:cancel_w ~h:30 ~text:cancel_label ~primary:false
      ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"classroom_poll_vote_footer" ~sep:8 ~margins:0
      (Layout.empty ~w:(max 0 (content_w - submit_w - cancel_w - 8)) ~h:30 ()
       :: [submit_btn; cancel_btn])
  in
  let popup =
    Layout.tower ~name:"classroom_poll_vote_popup" ~sep:8 ~hmargin:20
      ~vmargin:14 ~align:Draw.Min ~background:(dialog_card_background c)
      ([title; dialog_separator ~w:label_w ~color:c.dc_line]
       @ question_rooms @ [grid; error_room; footer])
  in
  show_modal popup

let show_poll_results_dialog (p : poll) (st : poll_stat) =
  let open Bogue in
  let c = dialog_colors () in
  let w = 540 in
  let content_w = w - 40 in
  let label_w = content_w - 24 in
  let title =
    Layout.resident ~w:label_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "classroom.poll_results"))
  in
  let question_rooms =
    wrapped_label_rooms ~w:label_w ~size:14 ~line_h:20
      ~fg:c.dc_text p.poll_question
  in
  let summary =
    Locale.tr "classroom.poll_voted" ^ ": "
    ^ string_of_int st.pst_voters ^ "/"
    ^ string_of_int st.pst_total_students
  in
  let summary_rooms =
    wrapped_label_rooms ~w:label_w ~size:12 ~line_h:18
      ~fg:c.dc_accent summary
  in
  let option_rooms =
    List.concat (List.mapi (fun i opt ->
      let count = Option.value ~default:0 (List.nth_opt st.pst_counts i) in
      let pct =
        if st.pst_voters > 0 then
          float_of_int count *. 100.0 /. float_of_int st.pst_voters
        else 0.0
      in
      let bar_len =
        max 0 (min 20 (int_of_float (pct /. 5.0 +. 0.5)))
      in
      let bar = String.make bar_len '#' in
      let label =
        Printf.sprintf "%c. %s"
          (Char.chr (Char.code 'A' + (i mod 26))) opt
      in
      let stat = Printf.sprintf "%d  (%.0f%%)  %s" count pct bar in
      wrapped_label_rooms ~w:label_w ~size:12 ~line_h:18
        ~fg:c.dc_text label
      @ wrapped_label_rooms ~w:label_w ~size:11 ~line_h:16
          ~fg:c.dc_muted stat
      @ [Layout.empty ~w:label_w ~h:4 ()]
    ) p.poll_options)
  in
  let content =
    Layout.tower ~name:"classroom_poll_results_content" ~sep:3 ~margins:0
      ~align:Draw.Min option_rooms
  in
  let content_room =
    if List.length option_rooms > 18 then
      Layout.make_clip ~w:content_w ~h:360 ~scrollbar:true content
    else content
  in
  let close_label = Locale.tr "font.close" in
  let close_w = dialog_button_width ~min_w:96 close_label in
  let close_btn =
    make_dialog_button ~w:close_w ~h:30 ~text:close_label ~primary:true
      ~action:(fun () -> close_modal ())
  in
  let footer =
    Layout.flat ~name:"classroom_poll_results_footer" ~sep:8 ~margins:0
      [Layout.empty ~w:(max 0 (content_w - close_w)) ~h:30 (); close_btn]
  in
  let popup =
    Layout.tower ~name:"classroom_poll_results_popup" ~sep:8 ~hmargin:20
      ~vmargin:14 ~align:Draw.Min ~background:(dialog_card_background c)
      ([title; dialog_separator ~w:label_w ~color:c.dc_line]
       @ question_rooms @ summary_rooms @ [content_room; footer])
  in
  show_modal popup

(* ── 右侧课堂面板 ── *)

let build_panel (ctx : gui_context) : Bogue.Layout.t =
  let open Bogue in
  let bg, fg, accent, muted = theme_panel_colors ctx in
  let panel_w = max 200 (!notes_width_ref - 20) in
  let clip_h = max 240 (!notes_panel_height - 8) in
  (* 聊天区独立固定在面板底部，占约四分之一高度（120–190 逻辑像素） *)
  let chat_area_h = max 120 (min 190 (clip_h / 4)) in
  (* 分区卡片：外边距 4 + 卡片内边距 6，内容宽度与按钮宽度统一 *)
  let outer_pad = 4 in
  let card_pad = 6 in
  let content_w = max 160 (panel_w - 2 * outer_pad - 2 * card_pad) in
  let half_w = max 60 ((content_w - 6) / 2) in
  let card_bg = Ui_colors.rgb_mix (255, 255, 255) bg 0.35 in
  let card_line = Ui_colors.rgb_mix accent bg 0.28 in
  let card_style =
    Layout.style_bg
      (Style.create
         ~background:(Style.Solid (Draw.opaque card_bg))
         ~border:(Style.mk_border
                    (Style.mk_line ~color:(Draw.opaque card_line) ~width:1 ()))
         ())
  in
  let btn_bg = Ui_colors.rgb_mix accent bg 0.16 in
  let btn_hover = Ui_colors.rgb_mix accent bg 0.28 in
  let btn_press = Ui_colors.rgb_mix accent bg 0.38 in
  let btn_line = Ui_colors.rgb_mix accent bg 0.45 in
  let make_button ?(primary = false) ?(w_override = 0) label_text action =
    let fg_color = if primary then (255, 255, 255) else accent in
    let lbl =
      Label.create ~size:12 ~align:Draw.Center
        ~fg:(Draw.opaque fg_color) label_text
    in
    let bw =
      if w_override > 0 then min content_w w_override
      else content_w
    in
    let off_bg = if primary then accent else btn_bg in
    let btn =
      Widget.button ~kind:Button.Trigger ~label:lbl
        ~bg_on:(Style.opaque_bg btn_press)
        ~bg_off:(Style.opaque_bg off_bg)
        ~bg_over:(Some (Style.opaque_bg btn_hover))
        ~border_color:(Draw.opaque btn_line)
        ~action:(fun _ -> action ())
        label_text
    in
    (bw, Layout.resident ~w:bw ~h:26 btn)
  in
  let pair_row (a : Layout.t) (b : Layout.t) : Layout.t =
    Layout.flat ~name:"classroom_btn_pair" ~sep:6 ~margins:0
      ~align:Draw.Min [a; b]
  in
  let text_rooms ?(size = 12) ?(line_h = 18) ?(color = fg) ?(w = content_w) text =
    if String.trim text = "" then []
    else wrapped_label_rooms ~w ~size ~line_h ~fg:color text
  in
  let card title children =
    let title_rooms =
      wrapped_label_rooms ~w:content_w ~size:12 ~line_h:18 ~fg:accent title
    in
    let sep = dialog_separator ~w:content_w ~color:card_line in
    Layout.tower ~name:"classroom_card" ~sep:4 ~hmargin:card_pad ~vmargin:4
      ~align:Draw.Min ~background:card_style
      (title_rooms @ [sep] @ children)
  in
  let content_rooms =
    match !session_ref with
    | None ->
        let create_label = Locale.tr "classroom.create" in
        let join_label = Locale.tr "classroom.join" in
        let _, create_btn =
          make_button ~primary:true create_label (fun () -> show_entry_dialog ())
        in
        let _, join_btn =
          make_button ~primary:false join_label (fun () -> show_entry_dialog ())
        in
        let _, compliance_btn =
          make_button ~primary:false (Locale.tr "classroom.compliance")
            (fun () -> show_compliance_dialog ())
        in
        ([card (Locale.tr "classroom.title")
            [create_btn; join_btn; compliance_btn]], None)
    | Some t ->
        let snap = Classroom_session.snapshot t in
        let status_text =
          match snap.snap_status with
          | Classroom_session.Connected -> "● " ^ Locale.tr "classroom.connected"
          | Classroom_session.Connecting ->
              "○ " ^ Locale.tr "classroom.connecting"
          | Classroom_session.Reconnecting ->
              "○ " ^ Locale.tr "classroom.connecting"
          | Classroom_session.Disconnected ->
              "○ " ^ Locale.tr "classroom.disconnected"
          | Classroom_session.Failed msg ->
              "! " ^ Locale.tr "classroom.disconnected" ^ " · " ^ msg
        in
        let status_rooms =
          text_rooms ~size:12 ~line_h:18
            ~color:(match snap.snap_status with
              | Classroom_session.Connected -> accent
              | _ -> muted)
            status_text
        in
        let room_rooms =
          text_rooms
            (Locale.tr "classroom.room_code" ^ ": " ^ snap.snap_room)
        in
        let identity_rooms =
          if snap.snap_role = Classroom_session.Teacher then
            if snap.snap_transport = Classroom_session.Relay_ws then
              text_rooms
                (Locale.tr "classroom.relay" ^ ": " ^ snap.snap_relay_url)
            else
              text_rooms
                (Locale.tr "classroom.address" ^ ": "
                 ^ local_addresses ~port:snap.snap_port)
          else
            text_rooms
              (snap.snap_teacher ^ " · " ^ snap.snap_name)
            @ (if snap.snap_transport = Classroom_session.Relay_ws then
                 text_rooms ~color:muted
                   (Locale.tr "classroom.relay" ^ ": "
                    ^ snap.snap_relay_url)
               else [])
        in
        let book_rooms =
          if String.trim snap.snap_book.bi_title = "" then []
          else text_rooms ~color:muted snap.snap_book.bi_title
        in
        let members_rooms =
          if snap.snap_role = Classroom_session.Teacher then
            let names = List.map (fun (m : member) -> m.m_name) snap.snap_members in
            let text =
              Printf.sprintf "[%d] " (List.length names)
              ^ (if names = [] then "" else ": " ^ String.concat ", " names)
            in
            text_rooms text
          else
            let text =
              Printf.sprintf "[%d] " (List.length snap.snap_members)
            in
            text_rooms text
        in
        let matches =
          snap.snap_role = Classroom_session.Student
          && book_matches ctx snap
        in
        let mismatch_rooms =
          if snap.snap_role = Classroom_session.Student
             && snap.snap_book.bi_hash <> ""
             && not (book_matches ctx snap)
          then
            text_rooms ~color:accent
              ("! " ^ Locale.tr "classroom.book_mismatch" ^ " "
               ^ snap.snap_book.bi_title)
          else []
        in
        let voice_rooms =
          let audio = snap.snap_audio in
          let err_rooms =
            match Classroom_voice.mic_error (),
                  Classroom_voice.playback_error () with
            | Some _, _ | _, Some _ ->
                text_rooms ~size:11 ~line_h:16 ~color:accent
                  (Locale.tr "classroom.voice_device_error")
            | None, None -> []
          in
          if snap.snap_status <> Classroom_session.Connected then
            text_rooms ~size:11 ~line_h:16 ~color:muted
              (Locale.tr "classroom.voice_disconnected")
          else if not snap.snap_audio_available then
            text_rooms ~size:11 ~line_h:16 ~color:muted
              (Locale.tr "classroom.voice_unavailable")
          else if not audio.ause_enabled then begin
            let controls =
              if snap.snap_role = Classroom_session.Teacher then
                let _, btn =
                  make_button ~primary:true (Locale.tr "classroom.voice_enable")
                    (fun () ->
                      if Classroom_session.set_audio_enabled t true then
                        refresh_ui ())
                in
                [btn]
              else []
            in
            text_rooms ~size:11 ~line_h:16 ~color:muted
              (Locale.tr "classroom.voice_off")
            @ controls
          end else begin
            let speaking_text =
              if String.trim audio.ause_speaking = "" then
                Locale.tr "classroom.voice_idle"
              else
                Locale.tr "classroom.voice_speaking" ^ ": "
                ^ audio.ause_speaking
            in
            let speaking_rooms =
              text_rooms ~size:12 ~line_h:18 ~color:accent speaking_text
            in
            let hint_rooms =
              text_rooms ~size:11 ~line_h:16 ~color:muted
                (Locale.tr "classroom.voice_headset_hint")
            in
            let secure_rooms =
              if audio.ause_encrypted then
                if snap.snap_audio_key_ready then
                  text_rooms ~size:11 ~line_h:16 ~color:muted
                    (Locale.tr "classroom.voice_encrypted")
                else
                  text_rooms ~size:11 ~line_h:16 ~color:muted
                    (Locale.tr "classroom.voice_waiting_key")
              else []
            in
            let transport_rooms =
              match snap.snap_audio_transport with
              | "udp" ->
                  text_rooms ~size:11 ~line_h:16 ~color:muted
                    (Locale.tr "classroom.voice_transport_udp")
              | "wss" ->
                  text_rooms ~size:11 ~line_h:16 ~color:muted
                    (Locale.tr "classroom.voice_transport_wss")
              | _ -> []
            in
            let controls =
              if snap.snap_role = Classroom_session.Teacher then begin
                let _, off_btn =
                  make_button ~primary:false ~w_override:half_w
                    (Locale.tr "classroom.voice_disable")
                    (fun () ->
                      ignore (Classroom_voice.set_mic t false);
                      ignore (Classroom_session.set_audio_enabled t false);
                      refresh_ui ())
                in
                let mic_on = Classroom_voice.mic_active () in
                let mic_label =
                  if mic_on then Locale.tr "classroom.voice_mic_off"
                  else Locale.tr "classroom.voice_mic_on"
                in
                let _, mic_btn =
                  make_button ~primary:(not mic_on) mic_label (fun () ->
                    toggle_voice_mic t ~teacher:true ~enable:(not mic_on))
                in
                let _, all_btn =
                  make_button ~primary:false ~w_override:half_w
                    (if audio.ause_all_muted then
                       Locale.tr "classroom.voice_all_unmute"
                     else Locale.tr "classroom.voice_all_mute")
                    (fun () ->
                      ignore
                        (Classroom_session.set_all_audio_muted t
                           (not audio.ause_all_muted));
                      refresh_ui ())
                in
                let allowed_rooms =
                  if audio.ause_allowed_student_id <> "" then begin
                    let aid = audio.ause_allowed_student_id in
                    let aname =
                      if audio.ause_allowed_student_name <> "" then
                        audio.ause_allowed_student_name
                      else aid
                    in
                    let is_muted = List.mem aid audio.ause_muted_ids in
                    let _, revoke_btn =
                      make_button ~primary:false ~w_override:half_w
                        (Locale.tr "classroom.voice_revoke")
                        (fun () ->
                          ignore
                            (Classroom_session.grant_audio_floor t aid false);
                          refresh_ui ())
                    in
                    let _, mute_btn =
                      make_button ~primary:false ~w_override:half_w
                        (if is_muted then Locale.tr "classroom.voice_unmute"
                         else Locale.tr "classroom.voice_mute")
                        (fun () ->
                          ignore
                            (Classroom_session.mute_audio_student t aid
                               (not is_muted));
                          refresh_ui ())
                    in
                    text_rooms
                      (Locale.tr "classroom.voice_allowed" ^ ": " ^ aname)
                    @ [pair_row revoke_btn mute_btn]
                  end else []
                in
                let request_rooms =
                  List.concat_map (fun (h : hand) ->
                    let _, btn =
                      make_button ~primary:false
                        (Locale.tr "classroom.voice_grant" ^ ": "
                         ^ h.hand_student_name)
                        (fun () ->
                          ignore
                            (Classroom_session.grant_audio_floor t
                               h.hand_student_id true);
                          refresh_ui ())
                    in
                    text_rooms
                      (Locale.tr "classroom.voice_request" ^ ": "
                       ^ h.hand_student_name)
                    @ [btn]) snap.snap_hands
                in
                [mic_btn; pair_row off_btn all_btn]
                @ allowed_rooms @ request_rooms
              end else begin
                let my_id = snap.snap_id in
                let allowed = audio.ause_allowed_student_id = my_id in
                let muted_by_teacher =
                  List.mem my_id audio.ause_muted_ids
                in
                let end_btn () =
                  let _, btn =
                    make_button ~primary:false
                      (Locale.tr "classroom.voice_end")
                      (fun () ->
                        ignore (Classroom_voice.set_mic t false);
                        ignore (Classroom_session.release_audio_floor t);
                        refresh_ui ())
                  in
                  [btn]
                in
                if audio.ause_all_muted then
                  text_rooms ~size:11 ~line_h:16 ~color:muted
                    (Locale.tr "classroom.voice_all_muted")
                  @ (if allowed then end_btn () else [])
                else if allowed && muted_by_teacher then
                  text_rooms ~size:11 ~line_h:16 ~color:muted
                    (Locale.tr "classroom.voice_you_muted")
                  @ end_btn ()
                else if allowed then begin
                  let mic_on = Classroom_voice.mic_active () in
                  let _, mic_btn =
                    make_button ~primary:(not mic_on) ~w_override:half_w
                      (if mic_on then Locale.tr "classroom.voice_mic_off"
                       else Locale.tr "classroom.voice_mic_on")
                      (fun () ->
                        toggle_voice_mic t ~teacher:false
                          ~enable:(not mic_on))
                  in
                  let _, stop_btn =
                    make_button ~primary:false ~w_override:half_w
                      (Locale.tr "classroom.voice_end")
                      (fun () ->
                        ignore (Classroom_voice.set_mic t false);
                        ignore (Classroom_session.release_audio_floor t);
                        refresh_ui ())
                  in
                  let level_rooms =
                    if mic_on then begin
                      let level = Classroom_voice.mic_level () in
                      let n = max 0 (min 10 (level / 10)) in
                      let bar =
                        String.make n '#' ^ String.make (10 - n) '.'
                      in
                      text_rooms ~size:11 ~line_h:16 ~color:muted
                        (Locale.tr "classroom.voice_level" ^ ": [" ^ bar ^ "]")
                    end else []
                  in
                  text_rooms ~size:11 ~line_h:16 ~color:accent
                    (Locale.tr "classroom.voice_granted")
                  @ [pair_row mic_btn stop_btn] @ level_rooms
                end else begin
                  let requested =
                    List.exists (fun (h : hand) ->
                      h.hand_student_id = my_id) snap.snap_hands
                  in
                  if requested then
                    text_rooms ~size:11 ~line_h:16 ~color:accent
                      (Locale.tr "classroom.voice_requested")
                    @ (let _, cancel_btn =
                         make_button ~primary:false
                           (Locale.tr "classroom.voice_cancel_request")
                           (fun () ->
                             ignore (Classroom_session.set_hand_raised t false);
                             refresh_ui ())
                       in
                       [cancel_btn])
                  else
                    let _, req_btn =
                      make_button ~primary:true
                        (Locale.tr "classroom.voice_request")
                        (fun () ->
                          ignore (Classroom_session.request_audio_floor t);
                          refresh_ui ())
                    in
                    [req_btn]
                end
              end
            in
            speaking_rooms @ controls @ secure_rooms
            @ transport_rooms @ hint_rooms @ err_rooms
          end
        in
        let student_control_rooms =
          if snap.snap_role = Classroom_session.Student then begin
            let follow_label =
              (if snap.snap_locked then "[L] "
               else if snap.snap_follow then "[x] "
               else "[ ] ")
              ^ Locale.tr "classroom.follow"
            in
            let _, follow_btn =
              make_button ~primary:false ~w_override:half_w follow_label
                (fun () ->
                  if not snap.snap_locked then begin
                    Classroom_session.set_follow t (not snap.snap_follow);
                    refresh_ui ()
                  end)
            in
            let go_rooms =
              if matches && snap.snap_page >= 1
                 && ctx.current_page () <> snap.snap_page then
                let label =
                  Locale.tr "classroom.go_teacher"
                  ^ " #" ^ string_of_int snap.snap_page
                in
                let _, btn =
                  make_button ~primary:true label (fun () ->
                    follow_jump_ref := true;
                    (try !go_page_abs_ref snap.snap_page with _ -> ());
                    follow_jump_ref := false)
                in
                [btn]
              else []
            in
            let raised =
              List.exists
                (fun (h : hand) -> h.hand_student_id = snap.snap_id)
                snap.snap_hands
            in
            let hand_label =
              if raised then Locale.tr "classroom.lower_hand"
              else Locale.tr "classroom.raise_hand"
            in
            let _, hand_btn =
              make_button ~primary:false ~w_override:half_w hand_label
                (fun () ->
                  ignore (Classroom_session.set_hand_raised t (not raised));
                  refresh_ui ())
            in
            go_rooms @ [pair_row follow_btn hand_btn]
          end else []
        in
        let teacher_hands_rooms =
          if snap.snap_role = Classroom_session.Teacher
             && snap.snap_hands <> []
          then begin
            let names =
              String.concat ", "
                (List.map (fun (h : hand) -> h.hand_student_name)
                   snap.snap_hands)
            in
            let _, clear_btn =
              make_button (Locale.tr "classroom.clear_hands") (fun () ->
                Classroom_session.clear_hands t;
                refresh_ui ())
            in
            text_rooms ~size:12 ~line_h:18 ~color:accent
              (Locale.tr "classroom.hands")
            @ text_rooms names @ [clear_btn]
          end else []
        in
        let teacher_lock_rooms =
          if snap.snap_role = Classroom_session.Teacher then begin
            let label =
              (if snap.snap_locked then "[x] " else "[ ] ") ^
              Locale.tr "classroom.follow"
            in
            let _, btn =
              make_button ~primary:false label (fun () ->
                Classroom_session.set_locked t (not snap.snap_locked);
                publish_teacher_now ctx t ~force:true;
                refresh_ui ())
            in
            [btn]
          end else []
        in
        let chat_heading =
          text_rooms ~size:12 ~line_h:18 ~color:accent
            (Locale.tr "classroom.chat")
        in
        let recent =
          let all = snap.snap_chat in
          let n = List.length all in
          let drop = max 0 (n - 8) in
          List.filteri (fun i _ -> i >= drop) all
        in
        let chat_rooms =
          List.concat_map (fun (m : chat_message) ->
            let text =
              let who =
                m.c_from
              in
              who ^ ": " ^ m.c_text
            in
            wrapped_label_rooms ~w:content_w ~size:11 ~line_h:16
              ~fg:(if m.c_role = "teacher" then accent else fg) text
          ) recent
        in
        let send_chat () =
          let text = String.trim !chat_draft_ref in
          if text <> ""
             && Classroom_session.add_chat t ~page:(ctx.current_page ()) text
          then begin
            chat_draft_ref := "";
            refresh_ui ()
          end
        in
        let send_label = Locale.tr "classroom.send" in
        let send_w = min 74 (max 56 (dialog_button_width ~min_w:56 send_label)) in
        let input_w = max 60 (content_w - send_w - 6) in
        let chat_input =
          Input_field.create ~font_size:12 ~width:input_w ~height:28
            ~prompt:(Locale.tr "classroom.chat_placeholder")
            ~bg_rgb:(Ui_colors.rgb_mix bg fg 0.96)
            ~fg_rgb:fg
            ~prompt_rgb:muted
            ~border_rgb:(Ui_colors.rgb_mix bg fg 0.72)
            ~max_chars:500
            ~on_change:(fun i -> chat_draft_ref := Input_field.get_text i)
            ~on_submit:(fun _ -> send_chat ())
            !chat_draft_ref
        in
        chat_input_ref := Some chat_input;
        let chat_input_room =
          match Input_field.layout chat_input with
          | Some r -> r
          | None -> Layout.empty ~w:input_w ~h:28 ()
        in
        let _, send_btn = make_button ~w_override:send_w send_label (fun () ->
          chat_draft_ref := Input_field.get_text chat_input;
          send_chat ())
        in
        let chat_row =
          Layout.flat ~name:"classroom_chat_row" ~sep:6 ~margins:0
            ~align:Draw.Min [chat_input_room; send_btn]
        in
        let quiz_rooms =
          if snap.snap_role = Classroom_session.Teacher then begin
            let loaded_quiz = !teacher_quiz_ref in
            let import_label = Locale.tr "classroom.import_quiz" in
            let _, import_btn =
              make_button ~primary:false import_label (fun () ->
                File_dialog.open_quiz_json_dialog
                  ~theme:(Ui_theme.current_theme_mode ())
                  ~initial_dir:(Engine.get_data_dir ())
                  ~on_open:(fun path ->
                    match parse_quiz_file path with
                    | Ok q ->
                        teacher_quiz_ref := Some q;
                        refresh_ui ()
                    | Error msg ->
                        show_info_dialog
                          (Locale.tr "classroom.import_quiz" ^ ": " ^ msg))
                  ())
            in
            let loaded_rooms =
              match loaded_quiz with
              | None -> []
              | Some q ->
                  text_rooms
                    (q.quiz_title ^ "  (" ^
                     string_of_int (List.length q.quiz_questions) ^ ")")
                  @ (let start_label = Locale.tr "classroom.start_quiz" in
                     [snd (make_button ~primary:true start_label (fun () ->
                        Classroom_session.teacher_start_quiz t q;
                        refresh_ui ()))])
            in
            let active_rooms =
              match snap.snap_quiz with
              | None -> []
              | Some q ->
                  let stats_rooms =
                    match snap.snap_quiz_stats with
                    | None -> []
                    | Some st ->
                        text_rooms
                          (string_of_int st.st_submissions ^ "/"
                           ^ string_of_int st.st_total_students
                           ^ "  ·  Ø "
                           ^ Printf.sprintf "%.1f" st.st_average)
                  in
                  let ended = snap.snap_quiz_ended in
                  let _, stats_btn =
                    make_button
                      ~w_override:(if ended then 0 else half_w)
                      (Locale.tr "classroom.view_stats") (fun () ->
                        match snap.snap_quiz_stats with
                        | Some st -> show_quiz_stats_dialog q.quiz_title st
                        | None -> ())
                  in
                  let action_rooms =
                    if ended then [stats_btn]
                    else begin
                      let _, end_btn =
                        make_button ~w_override:half_w
                          (Locale.tr "classroom.end_quiz") (fun () ->
                            Classroom_session.teacher_end_quiz t;
                            ignore (Classroom_session.save_teacher_results t
                                      ~data_dir:(Engine.get_data_dir ()));
                            refresh_ui ())
                      in
                      [pair_row stats_btn end_btn]
                    end
                  in
                  let ended_rooms =
                    if ended then
                      text_rooms ~color:muted (Locale.tr "classroom.quiz_ended")
                    else []
                  in
                  text_rooms ~color:accent q.quiz_title
                  @ stats_rooms @ ended_rooms @ action_rooms
            in
            [import_btn] @ loaded_rooms @ active_rooms
          end else begin
            match snap.snap_quiz with
            | None -> []
            | Some q ->
                let title_rooms = text_rooms ~color:accent q.quiz_title in
                let result_rooms =
                  match snap.snap_quiz_result with
                  | Some (_results, score) ->
                      text_rooms
                        (string_of_int score ^ "/"
                         ^ string_of_int (List.length q.quiz_questions))
                  | None ->
                      if snap.snap_quiz_submitted then
                        text_rooms (Locale.tr "classroom.quiz")
                      else if snap.snap_quiz_ended then
                        text_rooms ~color:muted (Locale.tr "classroom.quiz_ended")
                      else
                        [snd (make_button
                           (Locale.tr "classroom.answer_quiz") (fun () ->
                              show_quiz_answer_dialog t q))]
                in
                title_rooms @ result_rooms
          end
        in
        let poll_rooms =
          if snap.snap_role = Classroom_session.Teacher then begin
            let _, start_btn =
              make_button ~primary:false (Locale.tr "classroom.start_poll")
                (fun () -> show_poll_dialog t)
            in
            let active =
              match snap.snap_poll with
              | None -> []
              | Some p ->
                  let title = text_rooms ~color:accent p.poll_question in
                  let stats_rooms =
                    match snap.snap_poll_stats with
                    | None -> []
                    | Some st ->
                        text_rooms
                          (Locale.tr "classroom.poll_voted" ^ ": "
                           ^ string_of_int st.pst_voters ^ "/"
                           ^ string_of_int st.pst_total_students)
                        @ text_rooms (poll_counts_text p st)
                  in
                  let ended = snap.snap_poll_ended in
                  let ended_rooms =
                    if ended then
                      text_rooms ~color:muted (Locale.tr "classroom.poll_ended")
                    else []
                  in
                  let _, result_btn =
                    make_button
                      ~w_override:(if ended then 0 else half_w)
                      (Locale.tr "classroom.view_stats") (fun () ->
                        match snap.snap_poll_stats with
                        | Some st -> show_poll_results_dialog p st
                        | None -> ())
                  in
                  let action_rooms =
                    if ended then [result_btn]
                    else begin
                      let _, end_btn =
                        make_button ~w_override:half_w
                          (Locale.tr "classroom.end_poll") (fun () ->
                            Classroom_session.teacher_end_poll t;
                            refresh_ui ())
                      in
                      [pair_row result_btn end_btn]
                    end
                  in
                  title @ stats_rooms @ ended_rooms @ action_rooms
            in
            start_btn :: active
          end else begin
            match snap.snap_poll with
            | None -> []
            | Some p ->
                let title = text_rooms ~color:accent p.poll_question in
                let status_rooms =
                  if snap.snap_poll_ended then
                    text_rooms ~color:muted (Locale.tr "classroom.poll_ended")
                  else if snap.snap_poll_voted then
                    text_rooms ~color:accent (Locale.tr "classroom.poll_voted")
                  else
                    [snd (make_button ~primary:true (Locale.tr "classroom.vote")
                              (fun () -> show_poll_vote_dialog t p))]
                in
                let stats_rooms =
                  match snap.snap_poll_stats with
                  | Some st when snap.snap_poll_ended || snap.snap_poll_voted ->
                      text_rooms
                        (string_of_int st.pst_voters ^ "/"
                         ^ string_of_int st.pst_total_students)
                      @ text_rooms (poll_counts_text p st)
                  | _ -> []
                in
                let result_btn =
                  match snap.snap_poll_stats with
                  | Some st ->
                      [snd (make_button (Locale.tr "classroom.view_stats")
                                (fun () -> show_poll_results_dialog p st))]
                  | None -> []
                in
                title @ status_rooms @ stats_rooms @ result_btn
          end
        in
        let _, export_btn =
          make_button ~w_override:half_w (Locale.tr "classroom.export_record")
            (fun () ->
              match Classroom_session.export_classroom_record t
                      ~data_dir:(Engine.get_data_dir ()) with
              | Ok path ->
                  show_info_dialog
                    (Locale.tr "classroom.export_record" ^ ": " ^ path)
              | Error msg -> show_info_dialog msg)
        in
        let leave_label = Locale.tr "classroom.leave" in
        let _, leave_btn =
          make_button ~primary:false leave_label (fun () -> leave_classroom ())
        in
        let _, compliance_btn =
          make_button ~primary:false ~w_override:half_w
            (Locale.tr "classroom.compliance")
            (fun () -> show_compliance_dialog ())
        in
        let info_card =
          card (Locale.tr "classroom.title")
            (status_rooms @ room_rooms @ identity_rooms @ book_rooms
             @ members_rooms @ mismatch_rooms)
        in
        let voice_card = card (Locale.tr "classroom.voice") voice_rooms in
        let interaction_children =
          student_control_rooms @ teacher_lock_rooms @ teacher_hands_rooms
        in
        let interaction_cards =
          if interaction_children = [] then []
          else
            [card (Locale.tr "classroom.interaction") interaction_children]
        in
        let quiz_card = card (Locale.tr "classroom.quiz") quiz_rooms in
        let poll_card = card (Locale.tr "classroom.poll") poll_rooms in
        let actions_card =
          card (Locale.tr "classroom.actions")
            [pair_row export_btn compliance_btn; leave_btn]
        in
        let top_rooms =
          [info_card; voice_card] @ interaction_cards
          @ [quiz_card; poll_card; actions_card]
        in
        (* 聊天固定在底部独立卡片区域，消息增减不会推动上方课堂功能分区 *)
        let chat_bg = Ui_colors.rgb_mix fg bg 0.03 in
        let chat_list_h = max 30 (chat_area_h - 72) in
        let chat_messages =
          if chat_rooms = [] then
            Layout.empty ~w:content_w ~h:chat_list_h
              ~background:(Layout.opaque_bg chat_bg) ()
          else
            let list_content =
              Layout.tower ~name:"classroom_chat_messages" ~sep:2 ~margins:0
                ~align:Draw.Min ~background:(Layout.opaque_bg chat_bg) chat_rooms
            in
            Layout.make_clip ~w:content_w ~h:chat_list_h ~scrollbar:true
              list_content
        in
        let chat_card =
          Layout.tower ~name:"classroom_chat_card" ~sep:4 ~hmargin:card_pad
            ~vmargin:4 ~align:Draw.Min ~background:card_style
            (chat_heading
             @ [dialog_separator ~w:content_w ~color:card_line;
                chat_messages; chat_row])
        in
        let chat_area =
          Layout.tower ~name:"classroom_chat_area" ~sep:0 ~hmargin:outer_pad
            ~vmargin:0 ~align:Draw.Min [chat_card]
        in
        (top_rooms, Some chat_area)
  in
  let top_content, chat_opt = content_rooms in
  let est_h =
    List.fold_left (fun acc r ->
      acc + (try Layout.height r with _ -> 20) + 5) 0 top_content
  in
  let top_content_layout =
    Layout.tower ~name:"classroom_panel_content" ~sep:5
      ~hmargin:outer_pad ~vmargin:outer_pad ~align:Draw.Min top_content
  in
  match chat_opt with
  | None ->
      let clipped =
        if est_h > clip_h then
          Layout.make_clip ~w:panel_w ~h:clip_h ~scrollbar:true
            top_content_layout
        else top_content_layout
      in
      Layout.tower ~name:"classroom_panel" ~sep:0 ~hmargin:0 ~vmargin:0
        ~align:Draw.Min ~background:(Layout.opaque_bg bg) [clipped]
  | Some chat_area ->
      let top_h = max 100 (clip_h - chat_area_h - 22) in
      let top_clipped =
        if est_h > top_h then
          Layout.make_clip ~w:panel_w ~h:top_h ~scrollbar:true
            top_content_layout
        else top_content_layout
      in
      let sep =
        dialog_separator ~w:panel_w
          ~color:(Ui_colors.rgb_mix bg accent 0.35)
      in
      Layout.tower ~name:"classroom_panel" ~sep:2 ~hmargin:0 ~vmargin:2
        ~align:Draw.Min ~background:(Layout.opaque_bg bg)
        [top_clipped; sep; chat_area]

(* ── 轮询 ── *)

let rec poll_tick () =
  poll_timer_ref := None;
  (match !session_ref, !context_ref with
   | Some t, Some ctx ->
       Classroom_voice.sync t;
       let snap = Classroom_session.snapshot t in
       let voice_sig =
         Printf.sprintf "%b:%d:%b:%s:%s"
           (Classroom_voice.mic_active ())
           (Classroom_voice.mic_level () / 20)
           (Classroom_voice.playback_active ())
           (match Classroom_voice.mic_error () with Some s -> s | None -> "")
           (match Classroom_voice.playback_error () with Some s -> s | None -> "")
       in
       let voice_changed = voice_sig <> !last_voice_sig_ref in
       if voice_changed then last_voice_sig_ref := voice_sig;
       let changed = snap.snap_version <> !last_version_ref in
       if changed then begin
         last_version_ref := snap.snap_version;
         update_student_overlay ctx snap;
         sync_student_follow ctx snap;
         (match snap.snap_role, snap.snap_quiz with
          | Classroom_session.Student, Some q ->
              if (not snap.snap_quiz_submitted)
                 && not snap.snap_quiz_ended
                 && !last_quiz_dialog_id <> Some q.quiz_id
              then begin
                last_quiz_dialog_id := Some q.quiz_id;
                show_quiz_answer_dialog t q
              end
          | _ -> ())
       end;
       if changed || voice_changed then refresh_ui ();
       (match snap.snap_role with
        | Classroom_session.Teacher ->
            publish_teacher_now ctx t ~force:false
        | Classroom_session.Student -> ())
   | _ -> ());
  if !polling_ref then
    poll_timer_ref := Some (Bogue.Timeout.add 120 poll_tick)

let start_polling () =
  polling_ref := true;
  match !poll_timer_ref with
  | Some _ -> ()
  | None -> poll_tick ()

let stop_polling () =
  polling_ref := false;
  (match !poll_timer_ref with
   | Some tm -> (try Bogue.Timeout.cancel tm with _ -> ()); poll_timer_ref := None
   | None -> ())

(* ── GUI 插件接口 ── *)

let name = "Classroom"
let version = "1.2.0"
let description = "Classroom mode: LAN sync, public relay, discussion, poll and quiz"
let name_key = Some "classroom.title"
let description_key = None
let core = false

let show_classroom_mode () =
  match !context_ref with
  | None -> ()
  | Some _ ->
      if not (Gui_plugin_registry.is_enabled Gui_plugin_registry.default "Classroom") then
        ()
      else if !session_ref <> None then begin
        (try !apply_layout_mode_ref Classroom with _ -> ());
        (try !select_right_tab_ref "Classroom:classroom" with _ -> ());
        refresh_ui ()
      end else
        show_entry_dialog ()

let on_gui_load (ctx : gui_context) =
  context_ref := Some ctx;
  load_voice_dsp_settings ();
  (match load_setting "tls_ca_file" with
   | Some p when String.trim p <> "" ->
       Tls_support.set_custom_ca_file (Some (String.trim p))
   | _ -> Tls_support.set_custom_ca_file None);
  start_polling ()

let on_gui_unload () =
  stop_polling ();
  Classroom_voice.stop_all ();
  (match !session_ref with
   | Some t -> Classroom_session.close_session t; session_ref := None
   | None -> ());
  clear_classroom_highlights ();
  context_ref := None

let on_book_open (ctx : gui_context) (_book : Plugin_intf.book_handle) =
  (match !session_ref with
   | Some t when Classroom_session.role t = Classroom_session.Teacher ->
       teacher_pub_sig_ref := "";
       publish_teacher_now ctx t ~force:true
   | _ -> ());
  (match !session_ref with
   | Some t -> last_version_ref := -1; ignore t; refresh_ui ()
   | None -> ())

let on_book_close (ctx : gui_context) =
  (match !session_ref with
   | Some t when Classroom_session.role t = Classroom_session.Teacher ->
       teacher_pub_sig_ref := "";
       publish_teacher_now ctx t ~force:true
   | Some _ -> clear_classroom_highlights ()
   | None -> ())

let on_page_change (ctx : gui_context) (page : int) =
  ignore page;
  match !session_ref with
  | Some t when Classroom_session.role t = Classroom_session.Teacher ->
      publish_teacher_now ctx t ~force:false
  | Some t ->
      if not !follow_jump_ref then begin
        let snap = Classroom_session.snapshot t in
        if snap.snap_follow && snap.snap_page <> ctx.current_page () then begin
          Classroom_session.set_follow t false;
          last_version_ref := -1;
          refresh_ui ()
        end
      end;
      update_student_overlay ctx (Classroom_session.snapshot t)
  | None -> ()

let on_language_change (_ctx : gui_context) (_lang : Locale.lang) =
  if !session_ref <> None then begin
    last_version_ref := -1;
    refresh_ui ()
  end

let menu_items (_ctx : gui_context) : menu_item list =
  let base = [
    {
      mi_id = "classroom_open";
      mi_label = Locale.tr "classroom.title";
      mi_section = Menu_plugins;
      mi_order = 40;
      mi_enabled = None;
      mi_action = (fun _ -> show_classroom_mode ());
    };
  ] in
  if !session_ref <> None then
    base @ [{
      mi_id = "classroom_leave";
      mi_label = Locale.tr "classroom.leave";
      mi_section = Menu_plugins;
      mi_order = 41;
      mi_enabled = None;
      mi_action = (fun _ -> leave_classroom ());
    }]
  else base

let right_sidebar_tabs (ctx : gui_context) : right_sidebar_tab list =
  [{
    rst_id = "classroom";
    rst_title = Locale.tr "classroom.title";
    rst_build = (fun () -> build_panel ctx);
  }]

let toolbar_items (_ctx : gui_context) : toolbar_item list =
  [{
    ti_id = "classroom_toolbar";
    ti_label = Locale.tr "classroom.title";
    ti_order = 125;
    ti_visible = None;
    ti_active = Some (fun _ -> !session_ref <> None);
    ti_action = (fun _ -> show_classroom_mode ());
  }]
