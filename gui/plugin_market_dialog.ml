(** 插件市场弹窗：配置/拉取市场索引、列出可安装/可更新插件、异步下载并校验 SHA-256 后安装。 *)

open Ui_dialogs
open Plugin_market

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

type state =
  | Market_loading
  | Market_loaded of entry list
  | Market_failed of string

let show ~(save_setting : string -> string -> unit)
    ~(on_change : unit -> unit) () : unit =
  let initial_url =
    match !External_plugins.get_setting_ref setting_key with
    | Some u when String.trim u <> "" -> String.trim u
    | _ ->
        Option.value ~default:"" (Sys.getenv_opt "EBOOK_PLUGIN_MARKET_URL")
        |> String.trim
  in
  let url_text = ref initial_url in
  let search_text = ref "" in
  let search_applied = ref "" in
  let category_filter = ref "all" in
  let state =
    ref (if initial_url = "" then Market_failed (Locale.tr "plugin.market_no_url")
         else Market_loading)
  in
  let active_ref = ref true in
  let generation = ref 0 in
  let poll_timer : Bogue.Timeout.t option ref = ref None in
  let pending_fetch : (entry list, string) result option ref = ref None in
  let pending_install :
      (entry * (string, string) result) option ref = ref None in
  let downloading_id : string option ref = ref None in
  let rec render () =
    incr generation;
    let gen = !generation in
    active_ref := true;
    let open Bogue in
    let c = dialog_colors () in
    let w = 640 in
    let content_w = w - 40 in
    let title =
      Layout.resident ~w:content_w ~h:26
        (Widget.label ~size:17 ~align:Draw.Min
           ~fg:(Draw.opaque c.dc_text) (Locale.tr "plugin.market"))
    in
    let refresh_label = Locale.tr "plugin.market_refresh" in
    let refresh_w = dialog_button_width ~min_w:88 refresh_label in
    let input_w = max 120 (content_w - refresh_w - 8) in
    let refresh_btn =
      make_dialog_button ~w:refresh_w ~h:30 ~text:refresh_label ~primary:false
        ~action:(fun () ->
          let u = String.trim !url_text in
          (try save_setting setting_key u with _ -> ());
          if u = "" then begin
            state := Market_failed (Locale.tr "plugin.market_no_url");
            render ()
          end else begin
            state := Market_loading;
            pending_fetch := None;
            render ();
            ignore (Thread.create (fun () ->
              let res = fetch_index ~url:u ~timeout_ms:8000 in
              pending_fetch := Some res) ())
          end)
    in
    let url_input =
      Input_field.create ~font_size:13 ~width:input_w ~height:30
        ~prompt:"https://example.com/plugins/index.json"
        ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text
        ~prompt_rgb:c.dc_muted ~border_rgb:c.dc_input_border
        ~max_chars:500
        ~on_change:(fun inp -> url_text := Input_field.get_text inp)
        !url_text
    in
    let input_room =
      match Input_field.layout url_input with
      | Some r -> r
      | None -> Layout.empty ~w:input_w ~h:30 ()
    in
    let url_row =
      Layout.flat ~name:"plugin_market_url_row" ~sep:8 ~margins:0
        ~align:Draw.Min [input_room; refresh_btn]
    in
    let search_input =
      Input_field.create ~font_size:13 ~width:content_w ~height:30
        ~prompt:(Locale.tr "plugin.market_search")
        ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text
        ~prompt_rgb:c.dc_muted ~border_rgb:c.dc_input_border
        ~max_chars:200
        ~on_change:(fun inp -> search_text := Input_field.get_text inp)
        ~on_submit:(fun _ ->
          let s = String.trim !search_text in
          if s <> !search_applied then begin
            search_applied := s;
            render ()
          end)
        !search_text
    in
    let search_room =
      match Input_field.layout search_input with
      | Some r -> r
      | None -> Layout.empty ~w:content_w ~h:30 ()
    in
    let status_text =
      match !state with
      | Market_failed msg -> Some msg
      | Market_loading -> Some (Locale.tr "loading")
      | Market_loaded _ -> None
    in
    let content_room =
      match !state with
      | Market_failed msg ->
          let rooms =
            wrapped_label_rooms ~w:content_w ~size:12 ~line_h:18
              ~fg:c.dc_text msg
          in
          let rooms =
            if rooms = [] then
              [Layout.empty ~w:content_w ~h:20 ()]
            else rooms
          in
          Layout.tower ~name:"plugin_market_message" ~sep:4 ~margins:0
            ~align:Draw.Min rooms
      | Market_loading ->
          let rooms =
            wrapped_label_rooms ~w:content_w ~size:12 ~line_h:18
              ~fg:c.dc_muted (Locale.tr "loading")
          in
          let rooms =
            if rooms = [] then [Layout.empty ~w:content_w ~h:20 ()]
            else rooms
          in
          Layout.tower ~name:"plugin_market_loading" ~sep:4 ~margins:0
            ~align:Draw.Min rooms
      | Market_loaded [] ->
          let rooms =
            wrapped_label_rooms ~w:content_w ~size:12 ~line_h:18
              ~fg:c.dc_muted (Locale.tr "plugin.market_empty")
          in
          let rooms =
            if rooms = [] then [Layout.empty ~w:content_w ~h:20 ()]
            else rooms
          in
          Layout.tower ~name:"plugin_market_empty" ~sep:4 ~margins:0
            ~align:Draw.Min rooms
      | Market_loaded entries ->
          let installed = External_plugins.list_plugins () in
          let find_installed id =
            List.find_opt
              (fun (p : External_plugins.plugin_summary) ->
                p.External_plugins.s_id = id)
              installed
          in
          let row_w = content_w - 10 in
          let make_entry (entry : entry) =
            let header_text =
              entry.e_name ^ "  v" ^ entry.e_version
              ^ (if String.trim entry.e_author = "" then ""
                 else "  ·  " ^ entry.e_author)
            in
            let header =
              Layout.resident ~w:row_w ~h:24
                (Widget.label ~size:14 ~align:Draw.Min
                   ~fg:(Draw.opaque c.dc_text) header_text)
            in
            let meta_parts = ref [] in
            if entry.e_category <> "" && entry.e_category <> "other" then
              meta_parts := !meta_parts @ ["[" ^ entry.e_category ^ "]"];
            if entry.e_rating > 0.0 then
              meta_parts := !meta_parts @ [Printf.sprintf "★ %.1f" entry.e_rating];
            if entry.e_downloads > 0 then
              meta_parts := !meta_parts
                @ [Printf.sprintf "↓ %d" entry.e_downloads];
            if entry.e_signed then
              meta_parts := !meta_parts @ [Locale.tr "plugin.signed"];
            List.iter (fun t ->
              meta_parts := !meta_parts @ ["#" ^ t]) entry.e_tags;
            let meta_line = String.concat "  " !meta_parts in
            let meta_rooms =
              if meta_line = "" then []
              else
                wrapped_label_rooms ~w:row_w ~size:11 ~line_h:16
                  ~fg:c.dc_accent meta_line
            in
            let desc_rooms =
              if String.trim entry.e_description = "" then []
              else
                wrapped_label_rooms ~w:row_w ~size:11 ~line_h:16
                  ~fg:c.dc_muted entry.e_description
            in
            let compatible =
              entry_compatible ~app_version:Ui_dialogs.app_version entry
            in
            let inst = find_installed entry.e_id in
            let status_key =
              if not compatible then Some "plugin.market_incompatible"
              else
                match inst with
                | None -> None
                | Some p ->
                    if compare_versions p.External_plugins.s_version
                         entry.e_version < 0 then
                      Some "plugin.market_update_available"
                    else Some "plugin.market_installed"
            in
            let status_line =
              match status_key with
              | None -> ""
              | Some key ->
                  let base = Locale.tr key in
                  match inst with
                  | Some p when key = "plugin.market_update_available" ->
                      base ^ " (" ^ p.External_plugins.s_version
                      ^ " → " ^ entry.e_version ^ ")"
                  | Some p when key = "plugin.market_installed" ->
                      base ^ " v" ^ p.External_plugins.s_version
                  | _ -> base
            in
            let status_rooms =
              if status_line = "" then []
              else
                wrapped_label_rooms ~w:row_w ~size:11 ~line_h:16
                  ~fg:(if compatible then c.dc_accent else c.dc_muted)
                  status_line
            in
            let downloading =
              !downloading_id = Some entry.e_id
            in
            let needs_button =
              compatible && not downloading
              && (match inst with
                  | None -> true
                  | Some p ->
                      compare_versions p.External_plugins.s_version
                        entry.e_version < 0)
            in
            let action_rooms =
              if downloading then begin
                let lbl =
                  Widget.label ~size:12 ~align:Draw.Min
                    ~fg:(Draw.opaque c.dc_muted)
                    (Locale.tr "plugin.market_downloading")
                in
                [Layout.resident ~w:row_w ~h:24 lbl]
              end else if needs_button then begin
                let label = Locale.tr "plugin.market_install" in
                let bw = dialog_button_width ~min_w:96 label in
                let btn =
                  make_dialog_button ~w:bw ~h:28 ~text:label ~primary:true
                    ~action:(fun () ->
                      downloading_id := Some entry.e_id;
                      pending_install := None;
                      render ();
                      ignore (Thread.create (fun () ->
                        let res =
                          download_package
                            ~url:entry.e_download_url
                            ~timeout_ms:30000
                            ~expected_sha256:entry.e_sha256
                        in
                        pending_install := Some (entry, res)) ()))
                in
                let bw_actual, _ = Layout.get_size btn in
                [Layout.flat ~name:("plugin_market_action_" ^ entry.e_id)
                   ~sep:0 ~margins:0 ~align:Draw.Min
                   [Layout.empty ~w:(max 0 (row_w - bw_actual)) ~h:28 ();
                    btn]]
              end else []
            in
            let rooms =
              header :: meta_rooms @ desc_rooms @ status_rooms @ action_rooms
            in
            Layout.tower ~name:("plugin_market_row_" ^ entry.e_id)
              ~sep:3 ~hmargin:0 ~vmargin:5 ~align:Draw.Min rooms
          in
          let cats =
            "all"
            :: (entries
                |> List.map (fun (e : entry) -> e.e_category)
                |> List.filter (fun x -> String.trim x <> "")
                |> List.sort_uniq String.compare)
          in
          let cat_btn_bg = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.14 in
          let cat_btn_hover = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.24 in
          let cat_btn_on = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.34 in
          let cat_btn_press = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.42 in
          let cat_btn_line = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.42 in
          let cat_buttons =
            List.map (fun (cat : string) ->
              let text =
                if cat = "all" then Locale.tr "notes.filter_all" else cat
              in
              let lbl =
                Label.create ~size:11 ~align:Draw.Center
                  ~fg:(Draw.opaque c.dc_text) text
              in
              let tw, _ = Label.size lbl in
              let bw = min content_w (max 52 (tw + 20)) in
              let selected = !category_filter = cat in
              let btn =
                Widget.button ~kind:Button.Trigger ~label:lbl
                  ~bg_on:(Style.opaque_bg cat_btn_press)
                  ~bg_off:(Style.opaque_bg
                             (if selected then cat_btn_on else cat_btn_bg))
                  ~bg_over:(Some (Style.opaque_bg cat_btn_hover))
                  ~border_color:(Draw.opaque cat_btn_line)
                  ~action:(fun _ ->
                    if !category_filter <> cat then begin
                      category_filter := cat;
                      render ()
                    end)
                  text
              in
              (bw, Layout.resident ~w:bw ~h:24 btn)
            ) cats
          in
          let cat_rows =
            pack_rows ~max_w:content_w ~gap:6 cat_buttons
            |> List.map (fun row ->
                 let flat =
                   Layout.flat ~name:"plugin_market_category_row"
                     ~sep:6 ~margins:0 ~align:Draw.Min row
                 in
                 Layout.disable_resize flat;
                 flat)
          in
          let cat_row =
            Layout.tower ~name:"plugin_market_categories" ~sep:4
              ~margins:0 ~align:Draw.Min cat_rows
          in
          let needle =
            String.lowercase_ascii (String.trim !search_applied)
          in
          let matches (e : entry) =
            let text_match =
              needle = ""
              || contains_ci_sub e.e_name needle
              || contains_ci_sub e.e_description needle
              || contains_ci_sub e.e_author needle
              || contains_ci_sub e.e_id needle
              || contains_ci_sub e.e_category needle
              || List.exists
                   (fun t -> contains_ci_sub t needle) e.e_tags
            in
            let cat_match =
              !category_filter = "all" || e.e_category = !category_filter
            in
            text_match && cat_match
          in
          let filtered = List.filter matches entries in
          let rows = List.map make_entry filtered in
          let list_part =
            if rows = [] then
              let rooms =
                wrapped_label_rooms ~w:content_w ~size:12 ~line_h:18
                  ~fg:c.dc_muted (Locale.tr "search.no_match")
              in
              let rooms =
                if rooms = [] then [Layout.empty ~w:content_w ~h:20 ()]
                else rooms
              in
              Layout.tower ~name:"plugin_market_no_match" ~sep:4 ~margins:0
                ~align:Draw.Min rooms
            else
              Layout.tower ~name:"plugin_market_list" ~sep:4 ~margins:2
                ~align:Draw.Min rows
          in
          let content_tower =
            Layout.tower ~name:"plugin_market_list_filtered" ~sep:6
              ~margins:0 ~align:Draw.Min [cat_row; list_part]
          in
          let approx_h = List.length rows * 110 + 40 in
          if approx_h > 360 then
            Layout.make_clip ~w:content_w ~h:360 ~scrollbar:true content_tower
          else content_tower
    in
    ignore status_text;
    let close_label = Locale.tr "font.close" in
    let close_w = dialog_button_width ~min_w:96 close_label in
    let close_btn =
      make_dialog_button ~w:close_w ~h:30 ~text:close_label ~primary:false
        ~action:(fun () -> close_modal ())
    in
    let footer =
      Layout.flat ~name:"plugin_market_footer" ~sep:8 ~margins:0 [
        Layout.empty ~w:(max 0 (content_w - close_w)) ~h:30 ();
        close_btn;
      ]
    in
    let popup =
      Layout.tower ~name:"plugin_market_popup" ~sep:8 ~hmargin:20 ~vmargin:14
        ~align:Draw.Min ~background:(dialog_card_background c) [
        title;
        dialog_separator ~w:content_w ~color:c.dc_line;
        url_row;
        search_room;
        content_room;
        footer;
      ]
    in
    show_modal
      ~on_close:(fun () -> if !generation = gen then active_ref := false)
      popup;
    Sync.push (fun () -> (try Input_field.focus url_input with _ -> ()))
  and poll () =
    poll_timer := None;
    if !active_ref then begin
      (match !pending_fetch with
       | Some res ->
           pending_fetch := None;
           state := (match res with
                     | Ok entries ->
                         category_filter := "all";
                         Market_loaded entries
                     | Error msg -> Market_failed msg);
           render ()
       | None -> ());
      (match !pending_install with
       | Some (entry, res) ->
           pending_install := None;
           downloading_id := None;
           let outcome =
             match res with
             | Error msg -> Error msg
             | Ok zip_path ->
                 let r = External_plugins.install_zip zip_path in
                 (try Sys.remove zip_path with _ -> ());
                 (match r with
                  | Ok (_, name) -> Ok name
                  | Error msg -> Error msg)
           in
           (match outcome with
            | Ok name ->
                (try on_change () with _ -> ());
                close_modal ();
                show_info_dialog
                  (Locale.tr "plugin.install_success" ^ " " ^ name)
            | Error msg ->
                close_modal ();
                show_info_dialog
                  (Locale.tr "plugin.install_error" ^ " " ^ msg));
           ignore entry
       | None -> ());
      if !active_ref then
        poll_timer := Some (Bogue.Timeout.add 100 poll)
    end
  in
  render ();
  (* 初始索引地址非空时自动拉取一次 *)
  (if String.trim !url_text <> "" then begin
     pending_fetch := None;
     ignore (Thread.create (fun () ->
       let res = fetch_index ~url:(String.trim !url_text) ~timeout_ms:8000 in
       pending_fetch := Some res) ())
   end);
  poll_timer := Some (Bogue.Timeout.add 100 poll)
