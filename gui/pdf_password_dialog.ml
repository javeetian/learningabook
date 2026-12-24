(** PDF 密码输入与重试弹窗。 *)

open Ui_dialogs
open Ui_colors
open Left_panel

let show_pdf_password_dialog ~(kernel : Kernel.t) ~(path : string)
    ~(retry : bool) ~(on_ok : string -> unit) : unit =
  let open Bogue in
  let c = dialog_colors () in
  let w = 380 in
  let content_w = w - 40 in
  let title =
    Layout.resident ~w:content_w ~h:26
      (Widget.label ~size:16 ~align:Draw.Min
         ~fg:(Draw.opaque c.dc_text) (Locale.tr "pdf.password_title"))
  in
  let prompt_lines =
    wrapped_label_rooms ~w:content_w ~size:13 ~line_h:20
      ~fg:c.dc_text (Locale.tr "pdf.password_prompt")
  in
  let error_label =
    Widget.label ~size:12 ~align:Draw.Min
      ~fg:(Draw.opaque
             (if rgb_is_dark c.dc_card then (255, 140, 130) else (190, 60, 50)))
      (if retry then Locale.tr "pdf.password_error" else "")
  in
  let input_ref = ref None in
  let submit () =
    match !input_ref with
    | None -> ()
    | Some inp ->
        let pw = Input_field.get_text inp in
        let probe =
          match Kernel.request kernel "Reader"
                  ("probe_open:" ^ hex_encode_string pw ^ ":"
                   ^ hex_encode_string path) with
          | Some s -> s
          | None -> "ok"
        in
        if probe = "password" then begin
          Widget.set_text error_label (Locale.tr "pdf.password_error");
          Widget.update error_label;
          (try Input_field.focus inp with _ -> ())
        end else begin
          close_modal ();
          on_ok pw
        end
  in
  let input =
    Input_field.create ~font_size:14 ~width:content_w ~height:30
      ~prompt:(Locale.tr "pdf.password_prompt") ~max_chars:128
      ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text ~prompt_rgb:c.dc_muted
      ~border_rgb:c.dc_input_border
      ~on_submit:(fun _ -> submit ()) ""
  in
  input_ref := Some input;
  let input_room =
    match Input_field.layout input with
    | Some r -> r
    | None -> Layout.empty ~w:content_w ~h:30 ()
  in
  let cancel_btn =
    make_dialog_button ~w:88 ~h:30 ~text:(Locale.tr "pdf.password_cancel")
      ~primary:false ~action:(fun () -> close_modal ())
  in
  let ok_btn =
    make_dialog_button ~w:88 ~h:30 ~text:(Locale.tr "pdf.password_ok")
      ~primary:true ~action:(fun () -> submit ())
  in
  let footer =
    Layout.flat ~name:"pdf_password_footer" ~sep:8 ~margins:0 [
      Layout.empty ~w:(content_w - 88 - 8 - 88) ~h:30 ();
      cancel_btn;
      ok_btn;
    ]
  in
  let popup =
    Layout.tower ~name:"pdf_password_popup" ~sep:10 ~hmargin:20 ~vmargin:16
      ~align:Draw.Min ~background:(dialog_card_background c)
      (title :: prompt_lines
       @ [input_room;
          Layout.resident ~w:content_w ~h:20 error_label;
          footer])
  in
  show_modal popup;
  Sync.push (fun () -> (try Input_field.focus input with _ -> ()))
