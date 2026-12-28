(** 网络代理设置弹窗：手动输入 HTTP 代理地址（保存到设置 proxy_url）。 *)

open Runtime_state
open Ui_dialogs

let show_proxy_settings_dialog () : unit =
  let open Bogue in
  let c = dialog_colors () in
  let w = 540 in
  let content_w = w - 40 in
  let saved =
    match !db_ref with
    | Some db -> Option.value ~default:"" (Db.load_setting db "proxy_url")
    | None -> ""
  in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:17 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "proxy.title"))
  in
  let hint_rooms =
    wrapped_label_rooms ~w:content_w ~size:12 ~line_h:18
      ~fg:c.dc_muted (Locale.tr "proxy.hint")
  in
  let error_lbl =
    Widget.label ~size:11 ~align:Draw.Min ~fg:(Draw.opaque c.dc_accent) ""
  in
  let set_error msg =
    Widget.set_text error_lbl msg;
    Widget.update error_lbl
  in
  let submit_ref = ref (fun () -> ()) in
  let input =
    Input_field.create ~font_size:13 ~width:content_w ~height:32
      ~prompt:"http://127.0.0.1:7890"
      ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text
      ~prompt_rgb:c.dc_muted ~border_rgb:c.dc_input_border
      ~max_chars:500
      ~on_submit:(fun _ -> !submit_ref ())
      saved
  in
  let input_room =
    match Input_field.layout input with
    | Some r -> r
    | None -> Layout.empty ~w:content_w ~h:32 ()
  in
  let save_url url =
    match Network_proxy.set_url url with
    | Error _ ->
        set_error (Locale.tr "proxy.invalid");
        false
    | Ok () ->
        (match !db_ref with
         | Some db ->
             (try Db.save_setting db "proxy_url" url with _ -> ())
         | None -> ());
        true
  in
  submit_ref := (fun () ->
    let url = String.trim (Input_field.get_text input) in
    if save_url url then close_modal ());
  let clear_label = Locale.tr "proxy.clear" in
  let clear_w = dialog_button_width ~min_w:88 clear_label in
  let clear_btn =
    make_dialog_button ~w:clear_w ~h:30 ~text:clear_label ~primary:false
      ~action:(fun () ->
        ignore (save_url "");
        Input_field.set_text input "";
        close_modal ())
  in
  let cancel_label = Locale.tr "font.cancel" in
  let cancel_w = dialog_button_width ~min_w:88 cancel_label in
  let cancel_btn =
    make_dialog_button ~w:cancel_w ~h:30 ~text:cancel_label ~primary:false
      ~action:(fun () -> close_modal ())
  in
  let save_label = Locale.tr "proxy.save" in
  let save_w = dialog_button_width ~min_w:96 save_label in
  let save_btn =
    make_dialog_button ~w:save_w ~h:30 ~text:save_label ~primary:true
      ~action:(fun () -> !submit_ref ())
  in
  let footer =
    Layout.flat ~name:"proxy_settings_footer" ~sep:8 ~margins:0
      (Layout.empty
         ~w:(max 0 (content_w - clear_w - cancel_w - save_w - 16))
         ~h:30 ()
       :: [clear_btn; cancel_btn; save_btn])
  in
  let error_room = Layout.resident ~w:content_w ~h:18 error_lbl in
  let popup =
    Layout.tower ~name:"proxy_settings_popup" ~sep:8 ~hmargin:20 ~vmargin:14
      ~align:Draw.Min ~background:(dialog_card_background c)
      ([title; dialog_separator ~w:content_w ~color:c.dc_line]
       @ hint_rooms
       @ [input_room; error_room; footer])
  in
  show_modal popup;
  Sync.push (fun () -> (try Input_field.focus input with _ -> ()))
