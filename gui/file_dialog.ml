(** 自定义「打开电子书」文件对话框（独立 Bogue 窗口）：
    - 顶部显示当前目录与「上一级」按钮
    - 输入框实时按文件名过滤（目录与已注册格式支持的电子书文件）
    - 单击文件夹进入目录，单击电子书文件直接打开
    - 输入框使用 Input_field，带清晰竖线光标
    - 窗口尺寸 960×640，缩放窗口时按新尺寸重建内容并刷新主题配色 *)

open Bogue

external list_drives : unit -> string list = "caml_list_drives"

(** “此电脑”/磁盘列表视图的虚拟目录标记（不会与真实路径冲突） *)
let drives_view_marker = "\000drives"

let is_drives_view (dir : string) : bool = dir = drives_view_marker

let is_drive_root (path : string) : bool =
  let s = String.trim path in
  let n = String.length s in
  n >= 2 && s.[1] = ':'
  && (n = 2 || (n = 3 && (s.[2] = '\\' || s.[2] = '/')))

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

let looks_like_book name = Book_format.looks_like_supported name

let looks_like_theme name =
  let lower = String.lowercase_ascii name in
  let ends_with suffix =
    let ll = String.length lower and ls = String.length suffix in
    ll >= ls && String.sub lower (ll - ls) ls = suffix
  in
  ends_with ".json" || ends_with ".labtheme"

let looks_like_notes_file name =
  let lower = String.lowercase_ascii name in
  let ends_with suffix =
    let ll = String.length lower and ls = String.length suffix in
    ll >= ls && String.sub lower (ll - ls) ls = suffix
  in
  ends_with ".md" || ends_with ".markdown" || ends_with ".txt"

let looks_like_zip name =
  let lower = String.lowercase_ascii name in
  let n = String.length lower in
  n >= 4 && String.sub lower (n - 4) 4 = ".zip"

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
  if is_drives_view dir then
    list_drives ()
    |> List.filter_map (fun root ->
         let name_matches = q = "" || contains_sub_ci root q in
         if name_matches then Some (true, root, root) else None)
    |> List.sort (fun (_, n1, _) (_, n2, _) ->
         String.compare (String.lowercase_ascii n1)
           (String.lowercase_ascii n2))
  else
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

let drives_available () : bool =
  Sys.win32 && list_drives () <> []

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
      let update_path_ref : (unit -> unit) ref = ref (fun () -> ()) in
      let refresh_list_ref : (unit -> unit) ref = ref (fun () -> ()) in
      let navigate_ref : (string -> unit) ref = ref (fun _ -> ()) in
      let file_ref : (string -> unit) ref = ref (fun _ -> ()) in
      let search_ref : Input_field.t option ref = ref None in
      let current_clip : Layout.t option ref = ref None in
      let current_content : Layout.t option ref = ref None in
      let current_dir = ref dir in
      let dialog_layer_ref = ref None in
      (* 被 replace_room 分离的旧房间，其图层/纹理可能仍被本轮渲染队列引用。
         保留到后续帧再显式卸载纹理并移除旧控件连接，避免 GC finalizer
         在渲染过程中释放仍被引用的纹理导致 “Parameter 'texture' is invalid”。 *)
      let keep_content : Layout.t list ref = ref [] in
      let keep_clips : Layout.t list ref = ref [] in
      let release_old_rooms () =
        let release lst =
          List.iter (fun old ->
            (try
               List.iter Bogue__B_widget.remove_active_connections
                 (Bogue__B_layout.get_widgets (Obj.magic old))
             with _ -> ());
            (try Bogue__B_layout.delete_textures (Obj.magic old)
             with _ -> ())
          ) lst
        in
        let cs = !keep_clips and cc = !keep_content in
        keep_clips := [];
        keep_content := [];
        release cs;
        release cc
      in
      let rec release_old_tick () =
        if not !closed then begin
          release_old_rooms ();
          ignore (Timeout.add 300 (fun () -> release_old_tick ()))
        end
      in
      ignore (Timeout.add 300 (fun () -> release_old_tick ()));
      let with_layer layer f =
        let prev = Bogue__B_draw.get_current_layer () in
        Bogue__B_draw.set_current_layer layer;
        Fun.protect ~finally:(fun () -> Bogue__B_draw.set_current_layer prev) f
      in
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
      let navigate path =
        if is_drives_view path then begin
          current_dir := path;
          !update_path_ref ();
          !refresh_list_ref ()
        end else if Sys.file_exists path && Sys.is_directory path then begin
          current_dir := path;
          !update_path_ref ();
          !refresh_list_ref ()
        end
      in
      navigate_ref := navigate;
      file_ref := (fun path -> !close_ref (); on_open path);
      let rebuild_ref : (int -> int -> unit) ref = ref (fun _ _ -> ()) in
      (* 顶层房间自身不会收到 Bogue 的窗口缩放回调；真正被调用的是顶层
         布局的子房间 resize 函数，因此把回调挂在内容房间上。 *)
      let attach_resize_room room =
        Layout.disable_resize room;
        Layout.on_resize room (fun () ->
          match !root_ref with
          | Some root ->
              let w, h = Layout.get_size root in
              !rebuild_ref w h
          | None -> ())
      in
      (* 构建完整对话框内容；窗口缩放时按新尺寸重建，避免 Bogue 缓存纹理
         缩放后颜色/边框丢失。返回值即内容根房间。 *)
      let build_content ~(width : int) ~(height : int) ~(query : string)
          : Layout.t =
        let content_w = max 280 (width - 32) in
        let list_h = max 60 (height - 150) in
        let row_w = max 180 (content_w - 20) in
        let show_drives_btn = drives_available () in
        let button_fit_width min_w text =
          let lbl = Label.create ~size:14 text in
          let tw, _ = Label.size lbl in
          max min_w (tw + 24)
        in
        let up_text = Locale.tr "file_open.up" in
        let drives_text = Locale.tr "file_open.drives" in
        let up_btn_w = button_fit_width 84 up_text in
        let drives_btn_w = button_fit_width 96 drives_text in
        let path_chrome_w =
          if show_drives_btn then up_btn_w + 10 + drives_btn_w + 10
          else up_btn_w + 10
        in
        let path_w = max 100 (content_w - path_chrome_w) in
        let path_display () =
          if is_drives_view !current_dir then Locale.tr "file_open.drives"
          else truncate_width path_w !current_dir
        in
        let path_label =
          Widget.label ~size:13 ~align:Draw.Min
            ~fg:(Draw.opaque text_rgb) (path_display ())
        in
        update_path_ref := (fun () ->
          Widget.set_text path_label (path_display ());
          Widget.update path_label);
        let search_input =
          Input_field.create ~font_size:14 ~width:content_w ~height:34
            ~prompt:(Locale.tr "file_open.filter_placeholder")
            ~bg_rgb:page_bg ~fg_rgb:text_rgb ~prompt_rgb:muted_rgb
            ~border_rgb:line_rgb ~max_chars:80
            ~on_change:(fun _ -> !refresh_list_ref ())
            query
        in
        search_ref := Some search_input;
        let search_room =
          match Input_field.layout search_input with
          | Some r -> r
          | None -> Layout.empty ~w:content_w ~h:34 ()
        in
        let make_clip (q : string) : Layout.t =
          let in_drives_view = is_drives_view !current_dir in
          let entries = read_entries ~accept !current_dir q in
          let rows =
            if entries = [] then
              [ Layout.resident ~w:row_w ~h:48
                  (Widget.label ~size:13 ~align:Draw.Min
                     ~fg:(Draw.opaque muted_rgb)
                     (Locale.tr empty_key)) ]
            else
              List.map (fun (is_dir, name, path) ->
                let display =
                  if is_dir then
                    if in_drives_view then name else name ^ "/"
                  else name
                in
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
          Layout.make_clip ~w:(max 100 (content_w - 10)) ~h:list_h ~scrollbar:true content
        in
        let host =
          Layout.tower ~name:"file_list_host" ~sep:0 ~margins:0 [make_clip query]
        in
        Layout.disable_resize host;
        let initial_clip =
          try Some (List.hd (Layout.get_rooms host)) with _ -> None
        in
        current_clip := initial_clip;
        let refresh_list () =
          if not !closed then
            try
              let q = Input_field.get_text search_input in
              let new_clip =
                match !dialog_layer_ref with
                | Some layer -> with_layer layer (fun () -> make_clip q)
                | None -> make_clip q
              in
              match !current_clip with
              | Some old when Layout.replace_room ~by:new_clip old ->
                  keep_clips := old :: !keep_clips;
                  current_clip := Some new_clip
              | _ -> ()
            with _ -> ()
        in
        refresh_list_ref := refresh_list;
        let up_btn =
          make_button ~w:up_btn_w ~h:34 ~text:up_text
            ~bg:btn_bg ~hover:btn_hover ~press:btn_press ~fg:text_rgb
            ~border:line_rgb
            ~action:(fun () ->
              if is_drives_view !current_dir then ()
              else if show_drives_btn && is_drive_root !current_dir then
                navigate drives_view_marker
              else
                let p = Filename.dirname !current_dir in
                if p <> !current_dir then navigate p)
        in
        let drives_btn_opt =
          if show_drives_btn then
            Some
              (make_button ~w:drives_btn_w ~h:34
                 ~text:drives_text
                 ~bg:btn_bg ~hover:btn_hover ~press:btn_press ~fg:text_rgb
                 ~border:line_rgb
                 ~action:(fun () -> navigate drives_view_marker))
          else None
        in
        let path_room =
          Layout.resident ~w:path_w ~h:34 path_label
        in
        let path_row =
          Layout.flat ~name:"file_path_row" ~sep:10 ~margins:0 ~align:Draw.Min
            (up_btn
             :: (match drives_btn_opt with Some b -> [b] | None -> [])
             @ [path_room])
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
        let content =
          Layout.tower ~name:"file_dialog_content" ~sep:8
            ~hmargin:16 ~vmargin:12 ~align:Draw.Min
            ~background:(Layout.opaque_bg panel_bg)
            [path_row; search_room; host; footer]
        in
        attach_resize_room content;
        content
      in
      (* 独立窗口必须使用独立的 layer stack；否则对话框的 blit 会混入主窗口
         的 layer，关闭对话框释放纹理后主窗口重绘会引用已释放纹理。 *)
      let prev_layer = Bogue__B_draw.get_current_layer () in
      Draw.use_new_layer ();
      let initial_content = build_content ~width:960 ~height:640 ~query:"" in
      current_content := Some initial_content;
      let root =
        Layout.tower ~name:(Locale.tr title_key) ~sep:0
          ~hmargin:0 ~vmargin:0 ~align:Draw.Min
          ~background:(Layout.opaque_bg panel_bg)
          ~resize:Layout.Resize.Disable
          [initial_content]
      in
      dialog_layer_ref := Some (Bogue__B_layout.get_layer (Obj.magic root));
      Bogue__B_draw.set_current_layer prev_layer;
      root_ref := Some root;
      (* root 以 Resize.Disable 构造时会把子房间的 resize 函数清空，这里重新挂上 *)
      attach_resize_room initial_content;
      let rebuild width height =
        if not !closed then begin
          let width = max 320 width in
          let height = max 220 height in
          let query =
            match !search_ref with
            | Some s -> Input_field.get_text s
            | None -> ""
          in
          (match !search_ref with
           | Some s when Input_field.is_active s -> Input_field.clear_active ()
           | _ -> ());
          let new_content =
            match !dialog_layer_ref with
            | Some layer ->
                with_layer layer (fun () ->
                  build_content ~width ~height ~query)
            | None -> build_content ~width ~height ~query
          in
          match !current_content with
          | Some old when Layout.replace_room ~by:new_content old ->
              keep_content := old :: !keep_content;
              current_content := Some new_content;
              Layout.set_background root (Some (Layout.opaque_bg panel_bg));
              (try
                 Bogue__B_layout.update_current_geom (Obj.magic new_content)
               with _ -> ());
              (match !search_ref with
               | Some s -> Input_field.focus s
               | None -> ())
          | _ -> ()
        end
      in
      rebuild_ref := rebuild;
      let close () =
        if not !closed then begin
          closed := true;
          Input_field.clear_active ();
          (try Layout.destroy_window root with _ -> ());
          active_dialog := None;
          (* 等对话框窗口真正销毁并完成当前帧后再释放旧房间引用 *)
          ignore (Timeout.add 500 (fun () -> release_old_rooms ()))
        end
      in
      close_ref := close;
      active_dialog := Some root;
      (try Bogue__B_layout.add_window (Obj.magic root) with _ -> ());
      let rec try_focus n =
        if not !closed then begin
          if Layout.window_opt root <> None then begin
            match !search_ref with
            | Some s -> Input_field.focus s
            | None -> ()
          end else if n > 0 then
            ignore (Timeout.add 100 (fun () -> try_focus (n - 1)))
        end
      in
      ignore (Timeout.add 120 (fun () -> try_focus 30))

let open_book_dialog ~(theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ])
    ~(initial_dir : string) ~(on_open : string -> unit) () : unit =
  open_dialog ~theme ~initial_dir
    ~title_key:"file_open.title" ~empty_key:"file_open.empty"
    ~hint_key:"file_open.hint" ~accept:looks_like_book ~on_open ()

let open_theme_dialog ~(theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ])
    ~(initial_dir : string) ~(on_open : string -> unit) () : unit =
  open_dialog ~theme ~initial_dir
    ~title_key:"theme.import_title" ~empty_key:"theme.import_empty"
    ~hint_key:"theme.import_hint" ~accept:looks_like_theme ~on_open ()

let open_notes_dialog ~(theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ])
    ~(initial_dir : string) ~(on_open : string -> unit) () : unit =
  open_dialog ~theme ~initial_dir
    ~title_key:"file_import_notes.title" ~empty_key:"file_import_notes.empty"
    ~hint_key:"file_import_notes.hint" ~accept:looks_like_notes_file ~on_open ()

let open_plugin_zip_dialog
    ~(theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ])
    ~(initial_dir : string) ~(on_open : string -> unit) () : unit =
  open_dialog ~theme ~initial_dir
    ~title_key:"plugin.install" ~empty_key:"plugin.install_empty"
    ~hint_key:"plugin.install_hint" ~accept:looks_like_zip ~on_open ()

let looks_like_json name =
  let lower = String.lowercase_ascii name in
  String.length lower >= 5
  && String.sub lower 0 1 <> "."
  && String.sub lower (String.length lower - 5) 5 = ".json"

let open_quiz_json_dialog
    ~(theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ])
    ~(initial_dir : string) ~(on_open : string -> unit) () : unit =
  open_dialog ~theme ~initial_dir
    ~title_key:"classroom.import_quiz" ~empty_key:"classroom.import_empty"
    ~hint_key:"classroom.import_hint" ~accept:looks_like_json ~on_open ()
