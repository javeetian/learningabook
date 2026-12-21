(** 自定义「打开 EPUB」文件对话框（独立 Bogue 窗口）：
    - 顶部显示当前目录与「上一级」按钮
    - 输入框实时按文件名过滤（目录与 .epub 文件）
    - 单击文件夹进入目录，单击 EPUB 文件直接打开
    - 输入框使用 Input_field，带清晰竖线光标
    - 窗口尺寸 960×640，适配应用主题配色 *)

open Bogue

let clamp_byte v = max 0 (min 255 v)
let mix_rgb ((r1, g1, b1) : int * int * int)
    ((r2, g2, b2) : int * int * int) t =
  let f x y = clamp_byte (int_of_float (float x *. t +. float y *. (1. -. t) +. 0.5)) in
  (f r1 r2, f g1 g2, f b1 b2)
let shift_rgb ((r, g, b) : int * int * int) d =
  (clamp_byte (r + d), clamp_byte (g + d), clamp_byte (b + d))
let rgb_dark ((r, g, b) : int * int * int) = r + g + b < 360

let contains_sub_ci (hay : string) (needle : string) : bool =
  let h = String.lowercase_ascii hay and n = String.lowercase_ascii needle in
  let hl = String.length h and nl = String.length n in
  if nl = 0 then true
  else
    let rec loop i =
      if i + nl > hl then false
      else if String.sub h i nl = n then true
      else loop (i + 1)
    in
    loop 0

let looks_like_epub name =
  let lower = String.lowercase_ascii name in
  String.length lower > 5
  && String.sub lower (String.length lower - 5) 5 = ".epub"

let looks_like_theme name =
  let lower = String.lowercase_ascii name in
  let ends_with suffix =
    let ll = String.length lower and ls = String.length suffix in
    ll >= ls && String.sub lower (ll - ls) ls = suffix
  in
  ends_with ".json" || ends_with ".labtheme"

let active_dialog : Layout.t option ref = ref None

let make_button ~w ~h ~text ~bg ~hover ~press ~fg ~border ~action =
  let label = Label.create ~size:14 ~align:Draw.Center ~fg:(Draw.opaque fg) text in
  let btn =
    Widget.button ~kind:Button.Trigger ~label
      ~bg_off:(Style.opaque_bg bg)
      ~bg_on:(Style.opaque_bg press)
      ~bg_over:(Some (Style.opaque_bg hover))
      ~border_color:(Draw.opaque border)
      ~action:(fun _ -> action ())
      text
  in
  Layout.resident ~w ~h btn

let make_row_button ~w ~h ~text ~fg ~bg ~hover ~press ~border ~action =
  let label = Label.create ~size:14 ~align:Draw.Min ~fg:(Draw.opaque fg) text in
  let btn =
    Widget.button ~kind:Button.Trigger ~label
      ~bg_off:(Style.opaque_bg bg)
      ~bg_on:(Style.opaque_bg press)
      ~bg_over:(Some (Style.opaque_bg hover))
      ~border_color:(Draw.opaque border)
      ~action:(fun _ -> action ())
      text
  in
  Layout.resident ~w ~h btn

let read_entries ~(accept : string -> bool) (dir : string) (query : string)
    : (bool * string * string) list =
  let q = String.lowercase_ascii (String.trim query) in
  let names = try Sys.readdir dir |> Array.to_list with _ -> [] in
  let items =
    List.filter_map (fun name ->
      if name = "" || name.[0] = '.' then None
      else
        let path = Filename.concat dir name in
        let is_dir = try Sys.is_directory path with _ -> false in
        let lower = String.lowercase_ascii name in
        let name_matches = q = "" || contains_sub_ci lower q in
        if is_dir then
          if name_matches then Some (true, name, path) else None
        else if accept name then
          if name_matches then Some (false, name, path) else None
        else None
    ) names
  in
  List.sort (fun (d1, n1, _) (d2, n2, _) ->
    if d1 <> d2 then (if d1 then -1 else 1)
    else String.compare (String.lowercase_ascii n1) (String.lowercase_ascii n2)
  ) items

let open_dialog ~(theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ])
    ~(initial_dir : string) ~(title_key : string) ~(empty_key : string)
    ~(hint_key : string) ~(accept : string -> bool)
    ~(on_open : string -> unit) () : unit =
  match !active_dialog with
  | Some l when Layout.window_opt l <> None ->
      Layout.show_window l
  | _ ->
      let th = Styles.get_theme theme in
      let page_bg = th.Styles.bg_color in
      let panel_bg = th.Styles.sidebar_bg in
      let text_rgb = th.Styles.text_color in
      let accent_rgb = th.Styles.accent_color in
      let muted_rgb = mix_rgb text_rgb panel_bg 0.5 in
      let line_rgb = mix_rgb text_rgb panel_bg 0.22 in
      let hover_rgb = mix_rgb accent_rgb page_bg 0.16 in
      let press_rgb = mix_rgb accent_rgb page_bg 0.32 in
      let btn_bg = shift_rgb panel_bg (if rgb_dark panel_bg then 8 else -8) in
      let btn_hover = shift_rgb panel_bg (if rgb_dark panel_bg then 14 else -10) in
      let btn_press = shift_rgb panel_bg (if rgb_dark panel_bg then 24 else -22) in
      let dir =
        if Sys.file_exists initial_dir && Sys.is_directory initial_dir then initial_dir
        else
          (try Sys.getenv "HOME" with Not_found ->
             try Sys.getcwd () with _ -> ".")
      in
      let closed = ref false in
      let root_ref : Layout.t option ref = ref None in
      let close_ref : (unit -> unit) ref = ref (fun () -> ()) in
      let refresh_ref : (unit -> unit) ref = ref (fun () -> ()) in
      let navigate_ref : (string -> unit) ref = ref (fun _ -> ()) in
      let file_ref : (string -> unit) ref = ref (fun _ -> ()) in
      let current_dir = ref dir in
      let content_w = 928 in
      let list_h = 490 in
      let row_w = content_w - 20 in
      let path_w = content_w - 84 - 10 in
      let measure_font =
        try Some (Engine.open_font ~size:14 Engine.default_font_path)
        with _ -> None
      in
      let truncate_width max_w (s : string) : string =
        match measure_font with
        | None ->
            if String.length s > 100 then String.sub s 0 97 ^ "..." else s
        | Some font ->
            let max_w = max 20 max_w in
            let ell = "…" in
            let ell_w = Engine.display_width font ~char_spacing:0 ell in
            if Engine.display_width font ~char_spacing:0 s <= max_w then s
            else begin
              let n = String.length s in
              let i = ref 0 and last = ref 0 and stop = ref false in
              while !i < n && not !stop do
                let next = Engine.utf8_next_pos s !i in
                if Engine.display_width font ~char_spacing:0
                     (String.sub s 0 next) + ell_w > max_w
                then stop := true
                else begin
                  last := next;
                  i := next
                end
              done;
              String.sub s 0 !last ^ ell
            end
      in
      let path_label =
        Widget.label ~size:13 ~align:Draw.Min
          ~fg:(Draw.opaque text_rgb) (truncate_width path_w !current_dir)
      in
      let update_path_label () =
        Widget.set_text path_label (truncate_width path_w !current_dir);
        Widget.update path_label
      in
      let search_input =
        Input_field.create ~font_size:14 ~width:content_w ~height:34
          ~prompt:(Locale.tr "file_open.filter_placeholder")
          ~bg_rgb:page_bg ~fg_rgb:text_rgb ~prompt_rgb:muted_rgb
          ~border_rgb:line_rgb ~max_chars:80
          ~on_change:(fun _ -> !refresh_ref ())
          ""
      in
      let search_room =
        match Input_field.layout search_input with
        | Some r -> r
        | None -> Layout.empty ~w:content_w ~h:34 ()
      in
      let make_clip (query : string) : Layout.t =
        let entries = read_entries ~accept !current_dir query in
        let rows =
          if entries = [] then
            [ Layout.resident ~w:row_w ~h:48
                (Widget.label ~size:13 ~align:Draw.Min
                   ~fg:(Draw.opaque muted_rgb)
                   (Locale.tr empty_key)) ]
          else
            List.map (fun (is_dir, name, path) ->
              let display = if is_dir then name ^ "/" else name in
              let display = truncate_width (row_w - 12) display in
              let fg = if is_dir then accent_rgb else text_rgb in
              make_row_button ~w:row_w ~h:28 ~text:display ~fg
                ~bg:page_bg ~hover:hover_rgb ~press:press_rgb ~border:line_rgb
                ~action:(fun () ->
                  if is_dir then !navigate_ref path else !file_ref path)
            ) entries
        in
        let content =
          Layout.tower ~name:"file_list" ~sep:2 ~margins:4
            ~background:(Layout.opaque_bg page_bg) rows
        in
        Layout.make_clip ~w:content_w ~h:list_h ~scrollbar:true content
      in
      let host =
        Layout.tower ~name:"file_list_host" ~sep:0 ~margins:0 [make_clip ""]
      in
      Layout.disable_resize host;
      let current_clip = ref (List.hd (Layout.get_rooms host)) in
      let refresh_list () =
        if not !closed then
          try
            let query = Input_field.get_text search_input in
            let new_clip = make_clip query in
            if Layout.replace_room ~by:new_clip !current_clip then
              current_clip := new_clip
          with _ -> ()
      in
      refresh_ref := refresh_list;
      let navigate path =
        if Sys.file_exists path && Sys.is_directory path then begin
          current_dir := path;
          update_path_label ();
          refresh_list ()
        end
      in
      navigate_ref := navigate;
      file_ref := (fun path -> !close_ref (); on_open path);
      let up_btn =
        make_button ~w:84 ~h:34 ~text:(Locale.tr "file_open.up")
          ~bg:btn_bg ~hover:btn_hover ~press:btn_press ~fg:text_rgb
          ~border:line_rgb
          ~action:(fun () ->
            let p = Filename.dirname !current_dir in
            if p <> !current_dir then navigate p)
      in
      let path_room =
        Layout.resident ~w:path_w ~h:34 path_label
      in
      let path_row =
        Layout.flat ~name:"file_path_row" ~sep:10 ~margins:0 ~align:Draw.Min
          [up_btn; path_room]
      in
      let cancel_btn =
        make_button ~w:96 ~h:34 ~text:(Locale.tr "file_open.cancel")
          ~bg:btn_bg ~hover:btn_hover ~press:btn_press ~fg:text_rgb
          ~border:line_rgb
          ~action:(fun () -> !close_ref ())
      in
      let hint_room =
        Layout.resident ~w:(content_w - 96 - 10) ~h:34
          (Widget.label ~size:12 ~align:Draw.Min
             ~fg:(Draw.opaque muted_rgb) (Locale.tr hint_key))
      in
      let footer =
        Layout.flat ~name:"file_footer" ~sep:10 ~margins:0 ~align:Draw.Min
          [hint_room; cancel_btn]
      in
      let root =
        Layout.tower ~name:(Locale.tr title_key) ~sep:8
          ~hmargin:16 ~vmargin:12 ~align:Draw.Min
          ~background:(Layout.opaque_bg panel_bg)
          [path_row; search_room; host; footer]
      in
      root_ref := Some root;
      let close () =
        if not !closed then begin
          closed := true;
          Input_field.clear_active ();
          (try Layout.destroy_window root with _ -> ());
          active_dialog := None
        end
      in
      close_ref := close;
      active_dialog := Some root;
      (try Bogue__B_layout.add_window (Obj.magic root) with _ -> ());
      let rec try_focus n =
        if not !closed then begin
          if Layout.window_opt root <> None then begin
            Input_field.focus search_input
          end else if n > 0 then
            ignore (Timeout.add 100 (fun () -> try_focus (n - 1)))
        end
      in
      ignore (Timeout.add 120 (fun () -> try_focus 30))

let open_epub_dialog ~(theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ])
    ~(initial_dir : string) ~(on_open : string -> unit) () : unit =
  open_dialog ~theme ~initial_dir
    ~title_key:"file_open.title" ~empty_key:"file_open.empty"
    ~hint_key:"file_open.hint" ~accept:looks_like_epub ~on_open ()

let open_theme_dialog ~(theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ])
    ~(initial_dir : string) ~(on_open : string -> unit) () : unit =
  open_dialog ~theme ~initial_dir
    ~title_key:"theme.import_title" ~empty_key:"theme.import_empty"
    ~hint_key:"theme.import_hint" ~accept:looks_like_theme ~on_open ()
