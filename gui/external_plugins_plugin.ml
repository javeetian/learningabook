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

let make_context (ctx : gui_context) (plugin_id : string) : Yojson.Basic.t =
  let text, range = ctx.current_selection () in
  let sel_ok =
    External_plugins.plugin_has_permission plugin_id "reader.selection"
  in
  let book_ok =
    External_plugins.plugin_has_permission plugin_id "reader.books"
  in
  let sel =
    if sel_ok then
      `Assoc [
        ("text", `String text);
        ("range", match range with
          | Some (s, e) -> `List [`Int s; `Int e]
          | None -> `Null);
      ]
    else `Assoc [("text", `String ""); ("range", `Null)]
  in
  `Assoc [
    ("book", if book_ok then book_json ctx else `Null);
    ("page", `Int (if book_ok then ctx.current_page () else 0));
    ("total_pages", `Int (if book_ok then ctx.total_pages () else 0));
    ("fixed_layout", `Bool (if book_ok then ctx.is_fixed_layout () else false));
    ("selection", sel);
  ]

let selection_context_json (ctx : gui_context) (plugin_id : string)
    (sel : selection_menu_context) : Yojson.Basic.t =
  let sel_ok =
    External_plugins.plugin_has_permission plugin_id "reader.selection"
    || External_plugins.plugin_has_permission plugin_id "ui.selection_menu"
  in
  let book_ok =
    External_plugins.plugin_has_permission plugin_id "reader.books"
  in
  let highlight =
    if not sel_ok then `Null
    else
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
    if not sel_ok then `Null
    else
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
    ("book", if book_ok then book_json ctx else `Null);
    ("page", `Int (if book_ok then ctx.current_page () else 0));
    ("total_pages", `Int (if book_ok then ctx.total_pages () else 0));
    ("fixed_layout", `Bool (if book_ok then ctx.is_fixed_layout () else false));
    ("selection", `Assoc [
       ("text", `String (if sel_ok then sel.smc_text else ""));
       ("range", if sel_ok then `List [`Int ch; `Int s; `Int e] else `Null);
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
  External_plugins.invoke plugin_id id (make_context ctx plugin_id)

let invoke_action_extra (ctx : gui_context) (plugin_id : string) (id : string)
    (extra_fields : (string * Yojson.Basic.t) list) =
  let base =
    match make_context ctx plugin_id with `Assoc fields -> fields | _ -> []
  in
  External_plugins.invoke plugin_id id (`Assoc (base @ extra_fields))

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

(* 解析插件目录内的相对资源路径；拒绝绝对路径、盘符与 .. 路径穿越 *)
let resolve_plugin_asset (plugin_id : string) (rel : string) : string option =
  let rel = String.trim rel in
  if rel = "" then None
  else
    match External_plugins.plugin_dir_of plugin_id with
    | None -> None
    | Some dir ->
        let norm = String.map (fun c -> if c = '\\' then '/' else c) rel in
        let has_drive = String.length norm >= 2 && norm.[1] = ':' in
        let parts = String.split_on_char '/' norm in
        let bad =
          norm.[0] = '/' || has_drive
          || List.exists (fun s -> s = "..") parts
        in
        if bad then None
        else
          let segs = List.filter (fun s -> s <> "" && s <> ".") parts in
          if segs = [] then None
          else Some (List.fold_left Filename.concat dir segs)

(* 表格单元格截断：按字体实际宽度截断并追加省略号 *)
let measure_fonts : (int, Engine.font) Hashtbl.t = Hashtbl.create 4

let measure_font (size : int) : Engine.font option =
  match Hashtbl.find_opt measure_fonts size with
  | Some f -> Some f
  | None ->
      (try
         let f = Engine.open_font ~size Engine.default_font_path in
         Hashtbl.add measure_fonts size f;
         Some f
       with _ -> None)

let truncate_to_width ~(size : int) ~(max_w : int) (text : string) : string =
  if max_w <= 0 || text = "" then ""
  else
    match measure_font size with
    | None -> text
    | Some font ->
        let width s = Engine.display_width font ~char_spacing:0 s in
        if width text <= max_w then text
        else
          let ell = "…" in
          let ell_w = width ell in
          if max_w <= ell_w then ell
          else begin
            let positions = ref [0] in
            let i = ref 0 in
            let n = String.length text in
            while !i < n do
              let dec = String.get_utf_8_uchar text !i in
              let len = max 1 (Uchar.utf_decode_length dec) in
              i := min n (!i + len);
              positions := !i :: !positions
            done;
            let bounds = Array.of_list (List.rev !positions) in
            let lo = ref 0 and hi = ref (Array.length bounds - 1) in
            let best = ref 0 in
            while !lo <= !hi do
              let mid = (!lo + !hi) / 2 in
              let prefix = String.sub text 0 bounds.(mid) in
              if width prefix + ell_w <= max_w then begin
                best := bounds.(mid);
                lo := mid + 1
              end else hi := mid - 1
            done;
            String.sub text 0 !best ^ ell
          end

let pack_items_into_rows ~(max_w : int) ~(gap : int)
    (items : (int * 'a) list) : 'a list list =
  let rec loop cur_w cur_rev rows = function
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

let fit_image_dims ~(max_w : int) ~(max_h : int) ~(ow : int) ~(oh : int)
    ~(w_req : int) ~(h_req : int) : int * int =
  let ow = max 1 ow and oh = max 1 oh in
  let ratio = float_of_int ow /. float_of_int oh in
  if w_req > 0 && h_req > 0 then
    (max 1 (min max_w w_req), max 1 (min max_h h_req))
  else if w_req > 0 then begin
    let w = max 1 (min max_w w_req) in
    let h = max 1 (int_of_float (float_of_int w /. ratio +. 0.5)) in
    (w, min max_h h)
  end else if h_req > 0 then begin
    let h = max 1 (min max_h h_req) in
    let w = max 1 (int_of_float (float_of_int h *. ratio +. 0.5)) in
    (min max_w w, h)
  end else begin
    let scale =
      min 1.0
        (min (float_of_int max_w /. float_of_int ow)
           (float_of_int max_h /. float_of_int oh))
    in
    (max 1 (int_of_float (float_of_int ow *. scale +. 0.5)),
     max 1 (int_of_float (float_of_int oh *. scale +. 0.5)))
  end

let build_panel_layout (ctx : gui_context) (plugin_id : string)
    (panel : panel) ~(width : int) : Bogue.Layout.t =
  let open Bogue in
  let bg, fg, accent, muted = panel_colors ctx in
  let content_w = max 80 (width - 16) in
  let btn_bg = Ui_colors.rgb_mix accent bg 0.16 in
  let btn_hover = Ui_colors.rgb_mix accent bg 0.28 in
  let btn_press = Ui_colors.rgb_mix accent bg 0.38 in
  let btn_line = Ui_colors.rgb_mix accent bg 0.45 in
  let line_color = Ui_colors.rgb_mix bg fg 0.75 in
  let card_bg = Ui_colors.rgb_mix accent bg 0.06 in
  let align_of_string = function
    | "center" -> Draw.Center
    | "right" | "end" -> Draw.Max
    | _ -> Draw.Min
  in
  let aligned_rooms ~(align : Draw.align) ~(w : int) ~(size : int)
      ~(line_h : int) ~(color : int * int * int) (text : string) :
      Layout.t list =
    let max_units = max 16 (w / 8) in
    let wrapped = Ui_fallback_text.wrap_cjk ~max_units text in
    let lines =
      String.split_on_char '\n' wrapped |> List.filter (fun l -> l <> "")
    in
    List.map (fun line ->
      Layout.resident ~w ~h:line_h
        (Widget.label ~size ~align ~fg:(Draw.opaque color) line)
    ) lines
  in
  let make_small_button ?(size = 11) ?(border = btn_line) ~w ~h ~label_text
      ~color ~bg_off_color action =
    let lbl =
      Label.create ~size ~align:Draw.Center ~fg:(Draw.opaque color) label_text
    in
    let btn =
      Widget.button ~kind:Button.Trigger ~label:lbl
        ~bg_on:(Style.opaque_bg btn_press)
        ~bg_off:(Style.opaque_bg bg_off_color)
        ~bg_over:(Some (Style.opaque_bg btn_hover))
        ~border_color:(Draw.opaque border)
        ~action label_text
    in
    Layout.resident ~w ~h btn
  in
  let rec render_items ~(width : int) (items : panel_item list) :
      Layout.t list =
    List.concat_map (render_item ~width) items
  and render_item ~(width : int) (item : panel_item) : Layout.t list =
    let align = align_of_string item.pi_align in
    match String.lowercase_ascii (String.trim item.pi_kind) with
    | "heading" ->
        let text =
          resolve_text plugin_id item.pi_text_key item.pi_text
        in
        if String.trim text = "" then []
        else
          aligned_rooms ~align ~w:width ~size:13 ~line_h:20 ~color:accent text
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
          aligned_rooms ~align ~w:width ~size:12 ~line_h:18 ~color:fg text
    | "button" ->
        let label =
          resolve_text plugin_id item.pi_label_key item.pi_label
        in
        if String.trim label = "" || item.pi_action = "" then []
        else
          let label =
            truncate_to_width ~size:12 ~max_w:(max 20 (width - 24)) label
          in
          let lbl =
            Label.create ~size:12 ~align:Draw.Center
              ~fg:(Draw.opaque accent) label
          in
          let tw, _ = Label.size lbl in
          let bw = min width (max 76 (tw + 24)) in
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
    | "progress" ->
        let label =
          resolve_text plugin_id item.pi_label_key item.pi_label
        in
        let pct = Printf.sprintf "%.0f%%" item.pi_percent in
        let caption =
          if String.trim label = "" then pct else label ^ "  " ^ pct
        in
        let caption_rooms =
          aligned_rooms ~align ~w:width ~size:12 ~line_h:18 ~color:fg caption
        in
        let clamped = max 0.0 (min 100.0 item.pi_percent) in
        let fill_target =
          max 0 (min width
            (int_of_float
               (float_of_int width *. clamped /. 100.0 +. 0.5)))
        in
        let track_bg = Layout.opaque_bg (Ui_colors.rgb_mix bg fg 0.82) in
        let fill_bg = Layout.opaque_bg accent in
        if fill_target = 0 && not item.pi_animated then
          caption_rooms
          @ [Layout.empty ~w:width ~h:10 ~background:track_bg ()]
        else if item.pi_animated then begin
          let fill_room =
            Layout.empty ~w:(if fill_target > 0 then 0 else 0) ~h:10
              ~background:fill_bg ()
          in
          let rest_room =
            Layout.empty ~w:width ~h:10 ~background:track_bg ()
          in
          let bar =
            Layout.flat ~name:("external_progress_" ^ panel.pn_id)
              ~sep:0 ~margins:0 [fill_room; rest_room]
          in
          if fill_target > 0 then begin
            let avar = Avar.fromto ~duration:600 0 fill_target in
            Layout.animate_w fill_room avar;
            Layout.animate_w rest_room
              (Avar.apply (fun fw -> max 0 (width - fw)) avar)
          end;
          caption_rooms @ [bar]
        end else begin
          let rest = width - fill_target in
          let parts =
            [Layout.empty ~w:fill_target ~h:10 ~background:fill_bg ()]
            @ (if rest > 0 then
                 [Layout.empty ~w:rest ~h:10 ~background:track_bg ()]
               else [])
          in
          let bar =
            Layout.flat ~name:("external_progress_" ^ panel.pn_id)
              ~sep:0 ~margins:0 parts
          in
          Layout.disable_resize bar;
          caption_rooms @ [bar]
        end
    | "table" ->
        let cols = item.pi_columns in
        if cols = [] then []
        else begin
          let headers =
            List.map (fun c ->
              resolve_text plugin_id c.tc_label_key c.tc_label) cols
          in
          let ncols = List.length cols in
          let gap = 8 in
          let col_w = max 24 ((width - gap * (ncols - 1)) / ncols) in
          let col_widths =
            let last = max 24 (width - (ncols - 1) * (col_w + gap)) in
            List.init ncols (fun i -> if i = ncols - 1 then last else col_w)
          in
          let header_texts =
            List.mapi (fun i h ->
              if item.pi_sortable && item.pi_sort_column = i then
                h ^ (if item.pi_sort_desc then " ▼" else " ▲")
              else h) headers
          in
          let header_rooms =
            List.mapi (fun i (w, text) ->
              let display =
                truncate_to_width ~size:11 ~max_w:(max 8 (w - 8)) text
              in
              if item.pi_sortable && item.pi_sort_action <> "" then
                make_small_button ~size:11 ~border:line_color ~w ~h:20
                  ~label_text:(if String.trim display = "" then " " else display)
                  ~color:accent ~bg_off_color:bg
                  (fun _ ->
                    invoke_action_extra ctx plugin_id item.pi_sort_action [
                      ("table", `Assoc [
                        ("id", `String item.pi_id);
                        ("action", `String "sort");
                        ("column", `Int i);
                        ("current_column", `Int item.pi_sort_column);
                        ("current_desc", `Bool item.pi_sort_desc);
                      ])
                    ])
              else if String.trim display = "" then
                Layout.empty ~w ~h:20 ()
              else
                Layout.resident ~w ~h:20
                  (Widget.label ~size:11 ~align:Draw.Min
                     ~fg:(Draw.opaque accent) display)
            ) (List.combine col_widths header_texts)
          in
          let header =
            Layout.flat ~name:("external_table_header_" ^ panel.pn_id)
              ~sep:gap ~margins:0 ~align:Draw.Min header_rooms
          in
          Layout.disable_resize header;
          let line_room =
            Layout.empty ~w:width ~h:1
              ~background:(Layout.opaque_bg line_color) ()
          in
          let row_rooms =
            List.mapi (fun row_idx (row : table_cell list) ->
              let texts =
                List.init ncols (fun i ->
                  match List.nth_opt row i with
                  | Some cell ->
                      resolve_text plugin_id cell.tcell_key cell.tcell_text
                  | None -> "")
              in
              let cells =
                List.mapi (fun col_idx (w, text) ->
                  let display =
                    truncate_to_width ~size:11 ~max_w:(max 8 (w - 6)) text
                  in
                  if item.pi_action <> "" then
                    let label_text =
                      if String.trim display = "" then " " else display
                    in
                    let cells_json =
                      `List (List.map (fun t -> `String t) texts)
                    in
                    make_small_button ~size:11 ~border:line_color ~w ~h:20
                      ~label_text ~color:fg ~bg_off_color:bg
                      (fun _ ->
                        invoke_action_extra ctx plugin_id item.pi_action [
                          ("table", `Assoc [
                            ("id", `String item.pi_id);
                            ("action", `String "row");
                            ("row_index", `Int row_idx);
                            ("column", `Int col_idx);
                            ("cells", cells_json);
                          ])
                        ])
                  else if String.trim display = "" then
                    Layout.empty ~w ~h:20 ()
                  else
                    Layout.resident ~w ~h:20
                      (Widget.label ~size:11 ~align:Draw.Min
                         ~fg:(Draw.opaque fg) display)
                ) (List.combine col_widths texts)
              in
              let r =
                Layout.flat ~name:("external_table_row_" ^ panel.pn_id)
                  ~sep:gap ~margins:0 ~align:Draw.Min cells
              in
              Layout.disable_resize r;
              r
            ) item.pi_rows
          in
          header :: line_room :: row_rooms
        end
    | "image" ->
        let caption =
          resolve_text plugin_id item.pi_label_key item.pi_label
        in
        let caption_rooms =
          if String.trim caption = "" then []
          else
            aligned_rooms ~align ~w:width ~size:12 ~line_h:18 ~color:fg
              caption
        in
        let fallback_rooms =
          caption_rooms
          @ [Layout.resident ~w:width ~h:18
               (Widget.label ~size:11 ~align:Draw.Min
                  ~fg:(Draw.opaque muted) "[image]")]
        in
        let render_from path =
          match Engine.load_image_size path with
          | Some (ow, oh) ->
              (try
                 let dw, dh =
                   fit_image_dims ~max_w:width ~max_h:280
                     ~ow ~oh ~w_req:item.pi_width ~h_req:item.pi_height
                 in
                 let img = Widget.image ~w:dw ~h:dh path in
                 caption_rooms @ [Layout.resident ~w:dw ~h:dh img]
               with _ -> fallback_rooms)
          | None -> fallback_rooms
        in
        if String.trim item.pi_url <> "" then begin
          let url = String.trim item.pi_url in
          if not (External_plugins.plugin_has_permission plugin_id "network")
          then
            caption_rooms
            @ [Layout.resident ~w:width ~h:18
                 (Widget.label ~size:11 ~align:Draw.Min
                    ~fg:(Draw.opaque muted)
                    "[image: network permission required]")]
          else if not (External_plugins.valid_http_url url) then
            fallback_rooms
          else
            let cache = External_plugins.image_cache_path url in
            if Sys.file_exists cache then render_from cache
            else begin
              External_plugins.fetch_remote_image url;
              caption_rooms
              @ [Layout.resident ~w:width ~h:18
                   (Widget.label ~size:11 ~align:Draw.Min
                      ~fg:(Draw.opaque muted) "[image: loading...]")]
            end
        end else
          (match resolve_plugin_asset plugin_id item.pi_path with
           | Some path when Sys.file_exists path -> render_from path
           | _ -> caption_rooms)
    | "separator" | "divider" ->
        [Layout.empty ~w:width ~h:1
           ~background:(Layout.opaque_bg (Ui_colors.rgb_mix bg fg 0.8)) ()]
    | "spacer" ->
        [Layout.empty ~w:width ~h:item.pi_size ()]
    | "row" ->
        let children = item.pi_children in
        if children = [] then []
        else begin
          let gap = if item.pi_gap >= 0 then item.pi_gap else 8 in
          let n = List.length children in
          let avail = max 20 (width - gap * max 0 (n - 1)) in
          let weights =
            List.map (fun (c : panel_item) ->
              if c.pi_flex > 0.0 then c.pi_flex else 1.0) children
          in
          let total = List.fold_left (+.) 0.0 weights in
          let total = if total <= 0.0 then float_of_int n else total in
          let raw_widths =
            List.map (fun w ->
              max 16 (int_of_float (float_of_int avail *. w /. total))
            ) weights
          in
          let sum_raw = List.fold_left (+) 0 raw_widths in
          let widths =
            let rec adjust rem = function
              | [] -> []
              | [w] -> [max 16 (w + rem)]
              | w :: rest -> w :: adjust rem rest
            in
            adjust (avail - sum_raw) raw_widths
          in
          let cells =
            List.map2 (fun cw child ->
              let rooms = render_item ~width:cw child in
              let rooms =
                if rooms = [] then [Layout.empty ~w:cw ~h:1 ()] else rooms
              in
              match rooms with
              | [single] -> single
              | _ ->
                  Layout.tower ~name:"external_row_cell" ~sep:4 ~margins:0
                    ~align:Draw.Min rooms
            ) widths children
          in
          let row =
            Layout.flat ~name:"external_row" ~sep:gap ~margins:0
              ~align:Draw.Min cells
          in
          Layout.disable_resize row;
          [row]
        end
    | "column" | "group" ->
        let children = item.pi_children in
        if children = [] then []
        else
          let gap = if item.pi_gap >= 0 then item.pi_gap else 4 in
          let rooms = render_items ~width children in
          if rooms = [] then []
          else
            [Layout.tower ~name:"external_column" ~sep:gap ~margins:0
               ~align:Draw.Min rooms]
    | "card" | "section" ->
        let pad = item.pi_padding in
        let inner_w = max 40 (width - 2 * pad) in
        let title =
          resolve_text plugin_id item.pi_label_key item.pi_label
        in
        let title_rooms =
          if String.trim title = "" then []
          else
            aligned_rooms ~align:Draw.Min ~w:inner_w ~size:12 ~line_h:18
              ~color:accent title
        in
        let child_rooms = render_items ~width:inner_w item.pi_children in
        let rooms = title_rooms @ child_rooms in
        if rooms = [] then []
        else
          let card =
            Layout.tower ~name:"external_card" ~sep:4
              ~hmargin:pad ~vmargin:pad ~align:Draw.Min
              ~background:(Layout.opaque_bg card_bg) rooms
          in
          Layout.disable_resize card;
          [card]
    | _ ->
        let text =
          resolve_text plugin_id item.pi_text_key item.pi_text
        in
        if String.trim text = "" then []
        else
          aligned_rooms ~align ~w:width ~size:12 ~line_h:18 ~color:fg text
  in
  let title_text =
    resolve_text plugin_id panel.pn_title_key panel.pn_title
  in
  let title_rooms =
    if String.trim title_text = "" then []
    else
      aligned_rooms ~align:Draw.Min ~w:content_w ~size:13 ~line_h:20
        ~color:accent title_text
  in
  let item_rooms = render_items ~width:content_w panel.pn_items in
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
  let controls = External_plugins.parse_dialog_controls fields in
  let input_refs : (string * Input_field.t) list ref = ref [] in
  let checkbox_refs : (string * Widget.t) list ref = ref [] in
  let select_refs : (string * string list ref) list ref = ref [] in
  let multiselect_refs : (string * string list ref) list ref = ref [] in
  let build_option_grid (options : dialog_select_option list)
      ~(selected_ref : string list ref) ~(multi : bool) : Layout.t =
    let option_widgets : (string * Widget.t) list ref = ref [] in
    let opt_btn_bg = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.14 in
    let opt_btn_hover = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.24 in
    let opt_btn_on = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.34 in
    let opt_line = Ui_colors.rgb_mix c.dc_accent c.dc_card 0.42 in
    let built =
      List.map (fun (opt : dialog_select_option) ->
        let text =
          resolve_text plugin_id opt.dso_label_key opt.dso_label
        in
        let text =
          if String.trim text = "" then opt.dso_value else text
        in
        let lbl =
          Label.create ~size:12 ~align:Draw.Center
            ~fg:(Draw.opaque c.dc_text) text
        in
        let tw, _ = Label.size lbl in
        let bw = min label_w (max 56 (tw + 24)) in
        let btn =
          Widget.button ~kind:Button.Switch ~label:lbl
            ~state:(List.mem opt.dso_value !selected_ref)
            ~bg_on:(Style.opaque_bg opt_btn_on)
            ~bg_off:(Style.opaque_bg opt_btn_bg)
            ~bg_over:(Some (Style.opaque_bg opt_btn_hover))
            ~border_color:(Draw.opaque opt_line)
            ~action:(fun _ ->
              if multi then begin
                if List.mem opt.dso_value !selected_ref then
                  selected_ref :=
                    List.filter (fun s -> s <> opt.dso_value) !selected_ref
                else
                  selected_ref := !selected_ref @ [opt.dso_value]
              end else
                selected_ref := [opt.dso_value];
              List.iter (fun (fv, w) ->
                (try
                   Widget.set_state w (List.mem fv !selected_ref)
                 with _ -> ());
                (try Widget.update w with _ -> ())
              ) !option_widgets)
            text
        in
        option_widgets := (opt.dso_value, btn) :: !option_widgets;
        (bw, Layout.resident ~w:bw ~h:26 btn)
      ) options
    in
    let rows =
      pack_items_into_rows ~max_w:label_w ~gap:6 built
      |> List.map (fun row ->
           let flat =
             Layout.flat ~name:"external_dialog_select_row"
               ~sep:6 ~margins:0 ~align:Draw.Min row
           in
           Layout.disable_resize flat;
           flat)
    in
    Layout.tower ~name:"external_dialog_select"
      ~sep:4 ~margins:0 ~align:Draw.Min rows
  in
  let control_rooms =
    List.concat_map (fun control ->
      match control with
      | Dialog_input spec ->
          let label =
            resolve_text plugin_id spec.di_label_key spec.di_label
          in
          let label_rooms =
            if String.trim label = "" then []
            else
              wrapped_label_rooms ~w:label_w ~size:12 ~line_h:18
                ~fg:c.dc_text label
          in
          let inp =
            Input_field.create ~font_size:13 ~width:label_w ~height:30
              ~prompt:spec.di_placeholder
              ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text
              ~prompt_rgb:c.dc_muted ~border_rgb:c.dc_input_border
              ~max_chars:spec.di_max_chars spec.di_value
          in
          input_refs := (spec.di_id, inp) :: !input_refs;
          let layout_room =
            match Input_field.layout inp with
            | Some r -> r
            | None -> Layout.empty ~w:label_w ~h:30 ()
          in
          label_rooms @ [layout_room]
      | Dialog_checkbox spec ->
          let label =
            resolve_text plugin_id spec.dcb_label_key spec.dcb_label
          in
          let cb = Widget.check_box ~state:spec.dcb_checked () in
          checkbox_refs := (spec.dcb_id, cb) :: !checkbox_refs;
          let cb_room = Layout.resident ~w:22 ~h:22 cb in
          let label_rooms =
            if String.trim label = "" then []
            else
              wrapped_label_rooms ~w:(max 40 (label_w - 30)) ~size:12
                ~line_h:18 ~fg:c.dc_text label
          in
          (match label_rooms with
           | [] -> [cb_room]
           | first :: rest ->
               let first_line =
                 Layout.flat ~name:"external_dialog_checkbox"
                   ~sep:8 ~margins:0 ~align:Draw.Min [cb_room; first]
               in
               let content =
                 match rest with
                 | [] -> first_line
                 | _ ->
                     let rest_tower =
                       Layout.tower ~name:"external_dialog_checkbox_rest"
                         ~sep:0 ~margins:0 ~align:Draw.Min rest
                     in
                     Layout.tower ~name:"external_dialog_checkbox_row"
                       ~sep:0 ~margins:0 ~align:Draw.Min
                       [first_line; rest_tower]
               in
               [content])
      | Dialog_select spec ->
          let label =
            resolve_text plugin_id spec.dsel_label_key spec.dsel_label
          in
          let label_rooms =
            if String.trim label = "" then []
            else
              wrapped_label_rooms ~w:label_w ~size:12 ~line_h:18
                ~fg:c.dc_text label
          in
          if spec.dsel_options = [] then label_rooms
          else begin
            let selected = ref [spec.dsel_value] in
            let grid =
              build_option_grid spec.dsel_options
                ~selected_ref:selected ~multi:false
            in
            select_refs := (spec.dsel_id, selected) :: !select_refs;
            label_rooms @ [grid]
          end
      | Dialog_multiselect spec ->
          let label =
            resolve_text plugin_id spec.dms_label_key spec.dms_label
          in
          let label_rooms =
            if String.trim label = "" then []
            else
              wrapped_label_rooms ~w:label_w ~size:12 ~line_h:18
                ~fg:c.dc_text label
          in
          if spec.dms_options = [] then label_rooms
          else begin
            let selected = ref spec.dms_values in
            let grid =
              build_option_grid spec.dms_options
                ~selected_ref:selected ~multi:true
            in
            multiselect_refs := (spec.dms_id, selected) :: !multiselect_refs;
            label_rooms @ [grid]
          end
    ) controls
  in
  let first_input_value () =
    match List.rev !input_refs with
    | (_, inp) :: _ -> Some (Input_field.get_text inp)
    | [] -> None
  in
  let collect_values () =
    let entries = ref [] in
    let add id v =
      entries := (id, v) :: List.filter (fun (k, _) -> k <> id) !entries
    in
    List.iter (fun (id, inp) ->
      add id (`String (Input_field.get_text inp)))
      (List.rev !input_refs);
    List.iter (fun (id, cb) ->
      let st = try Widget.get_state cb with _ -> false in
      add id (`Bool st)) (List.rev !checkbox_refs);
    List.iter (fun (id, selected) ->
      let v = match !selected with s :: _ -> s | [] -> "" in
      add id (`String v)) (List.rev !select_refs);
    List.iter (fun (id, selected) ->
      add id (`List (List.map (fun s -> `String s) !selected)))
      (List.rev !multiselect_refs);
    `Assoc (List.rev !entries)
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
            let input_value = first_input_value () in
            let values = collect_values () in
            close_modal ();
            let event_fields = [
              ("plugin_id", `String plugin_id);
              ("dialog_id", `String dialog_id);
              ("button_id", `String id);
            ] in
            let event_fields =
              if controls <> [] then
                event_fields @ [("values", values)]
              else event_fields
            in
            let event_fields =
              match input_value with
              | Some v -> event_fields @ [("input_value", `String v)]
              | None -> event_fields
            in
            External_plugins.send_event_to plugin_id "dialog_button" event_fields)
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
    @ (if message_rooms = [] && control_rooms = [] then []
       else dialog_separator ~w:label_w ~color:c.dc_line :: message_rooms)
    @ control_rooms
    @ [footer]
  in
  let popup =
    Layout.tower ~name:"external_plugin_dialog" ~sep:10 ~hmargin:20 ~vmargin:16
      ~align:Draw.Min ~background:(dialog_card_background c) body_rooms
  in
  show_modal popup;
  (match List.rev !input_refs with
   | (_, inp) :: _ ->
       Sync.push (fun () -> (try Input_field.focus inp with _ -> ()))
   | [] -> ())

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
  External_plugins.notify_ui_ref := (fun () ->
    try
      Bogue.Sync.push (fun () ->
        try !External_plugins.refresh_ui_ref () with _ -> ())
    with _ -> ());
  External_plugins.execute_commands_ref := (fun plugin_id cmds ->
    handle_commands ctx plugin_id cmds);
  External_plugins.start_enabled_plugins ();
  start_polling ()

let on_gui_unload () =
  stop_polling ();
  External_plugins.shutdown ();
  External_plugins.notify_ui_ref := (fun () -> ());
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
                  (selection_context_json ctx plugin_id sel_ctx));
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
