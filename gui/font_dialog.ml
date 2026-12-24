(** 字体选择与字体名称映射：字体列表构建、字体选择弹窗、应用字体。 *)

open Runtime_state
open Ui_dialogs

type host = {
  h_do_full_layout : unit -> unit;
  h_render_cur : unit -> unit;
  h_refresh_statusbar : unit -> unit;
  h_refresh_toc : unit -> unit;
}

let host_ref : host option ref = ref None
let set_host h = host_ref := Some h
let call_host f = match !host_ref with Some h -> f h | None -> ()

(** 应用字体：更新阅读区与状态栏字体，保存设置并重排 *)
let apply_font path =
  match !kernel_ref, !db_ref with
  | Some _kernel, Some db ->
      (try
         let new_font = Engine.open_font ~size:!Menubar.font_size_ref path in
         engine_font := Some new_font;
         (match !status_font_ref with
          | Some _ ->
              (try status_font_ref := Some (Engine.open_font ~size:14 path)
               with _ -> ())
          | None -> ());
         Db.save_setting db "font_path" path;
         call_host (fun h -> h.h_do_full_layout ());
         call_host (fun h -> h.h_render_cur ());
         call_host (fun h -> h.h_refresh_statusbar ());
         call_host (fun h -> h.h_refresh_toc ());
         !refresh_notes_ref ()
       with e ->
         Printf.eprintf "[font] Failed to apply font %s: %s\n%!"
           path (Printexc.to_string e))
  | _ -> ()

(* ── 字体名称映射与列表构建 ── *)

type font_category = Font_cjk | Font_latin | Font_other

type font_choice = {
  fc_name : string;
  fc_path : string;
  fc_group : int;   (* 0 推荐，1 中文字体，2 常用西文，3 其他系统字体 *)
  fc_search : string;
  fc_rank : int;
}

let font_file_base (path : string) : string =
  let base = Filename.basename path in
  try Filename.chop_extension base with Invalid_argument _ -> base

let norm_font_path (p : string) : string =
  let b = Buffer.create (String.length p) in
  String.iter (fun ch ->
    Buffer.add_char b (if ch = '\\' then '/' else Char.lowercase_ascii ch)) p;
  Buffer.contents b

let contains_sub_ci (haystack : string) (needle : string) : bool =
  let hl = String.length haystack and nl = String.length needle in
  if nl = 0 then true
  else
    let rec loop i =
      if i + nl > hl then false
      else if String.sub haystack i nl = needle then true
      else loop (i + 1)
    in
    loop 0

let font_name_table : (string, string * string * font_category) Hashtbl.t =
  Hashtbl.create 128
let font_rank_table : (string, int) Hashtbl.t = Hashtbl.create 128

let () =
  let add rank (base, zh, en, cat) =
    Hashtbl.replace font_name_table base (zh, en, cat);
    Hashtbl.replace font_rank_table base rank
  in
  let add_all start entries =
    List.iteri (fun i e -> add (start + i) e) entries
  in
  add_all 0 [
    (* 中文字体：常用字体排在前面 *)
    ("msyh", "微软雅黑", "Microsoft YaHei", Font_cjk);
    ("msyhl", "微软雅黑 Light", "Microsoft YaHei Light", Font_cjk);
    ("msyhbd", "微软雅黑 Bold", "Microsoft YaHei Bold", Font_cjk);
    ("simsun", "宋体", "SimSun", Font_cjk);
    ("simsunb", "宋体-ExtB", "SimSun-ExtB", Font_cjk);
    ("simsunextg", "宋体-ExtG", "SimSun-ExtG", Font_cjk);
    ("simhei", "黑体", "SimHei", Font_cjk);
    ("simkai", "楷体", "KaiTi", Font_cjk);
    ("simfang", "仿宋", "FangSong", Font_cjk);
    ("deng", "等线", "DengXian", Font_cjk);
    ("dengl", "等线 Light", "DengXian Light", Font_cjk);
    ("dengb", "等线 Bold", "DengXian Bold", Font_cjk);
    ("simyou", "幼圆", "YouYuan", Font_cjk);
    ("simli", "隶书", "LiSu", Font_cjk);
    ("stxihei", "华文细黑", "STXihei", Font_cjk);
    ("stkaiti", "华文楷体", "STKaiti", Font_cjk);
    ("stsong", "华文宋体", "STSong", Font_cjk);
    ("stfangsong", "华文仿宋", "STFangsong", Font_cjk);
    ("stzhongs", "华文中宋", "STZhongsong", Font_cjk);
    ("sthupo", "华文琥珀", "STHupo", Font_cjk);
    ("stcaiyun", "华文彩云", "STCaiyun", Font_cjk);
    ("stliti", "华文隶书", "STLiti", Font_cjk);
    ("stxingkai", "华文行楷", "STXingkai", Font_cjk);
    ("stxinwei", "华文新魏", "STXinwei", Font_cjk);
    ("fzstk", "方正舒体", "FZShuTi", Font_cjk);
    ("fzytk", "方正姚体", "FZYaoTi", Font_cjk);
    ("msjh", "微软正黑体", "Microsoft JhengHei", Font_cjk);
    ("msjhl", "微软正黑体 Light", "Microsoft JhengHei Light", Font_cjk);
    ("msjhbd", "微软正黑体 Bold", "Microsoft JhengHei Bold", Font_cjk);
    ("mingliu", "细明体", "MingLiU", Font_cjk);
    ("mingliub", "细明体-ExtB", "MingLiU-ExtB", Font_cjk);
    ("msgothic", "MS Gothic", "MS Gothic", Font_cjk);
    ("msmincho", "MS Mincho", "MS Mincho", Font_cjk);
    ("yugothr", "Yu Gothic Regular", "Yu Gothic Regular", Font_cjk);
    ("yugothb", "Yu Gothic Bold", "Yu Gothic Bold", Font_cjk);
    ("yugothl", "Yu Gothic Light", "Yu Gothic Light", Font_cjk);
    ("yugothm", "Yu Gothic Medium", "Yu Gothic Medium", Font_cjk);
    ("yumincho", "Yu Mincho", "Yu Mincho", Font_cjk);
    ("malgun", "Malgun Gothic", "Malgun Gothic", Font_cjk);
    ("malgunbd", "Malgun Gothic Bold", "Malgun Gothic Bold", Font_cjk);
    ("malgunsl", "Malgun Gothic Semilight", "Malgun Gothic Semilight", Font_cjk);
    ("arialuni", "Arial Unicode MS", "Arial Unicode MS", Font_cjk);
  ];
  add_all 0 [
    (* 常用西文字体 *)
    ("arial", "Arial", "Arial", Font_latin);
    ("arialbd", "Arial Bold", "Arial Bold", Font_latin);
    ("ariali", "Arial Italic", "Arial Italic", Font_latin);
    ("arialbi", "Arial Bold Italic", "Arial Bold Italic", Font_latin);
    ("arialn", "Arial Narrow", "Arial Narrow", Font_latin);
    ("times", "Times New Roman", "Times New Roman", Font_latin);
    ("timesbd", "Times New Roman Bold", "Times New Roman Bold", Font_latin);
    ("timesi", "Times New Roman Italic", "Times New Roman Italic", Font_latin);
    ("timesbi", "Times New Roman Bold Italic", "Times New Roman Bold Italic", Font_latin);
    ("calibri", "Calibri", "Calibri", Font_latin);
    ("calibrib", "Calibri Bold", "Calibri Bold", Font_latin);
    ("calibrii", "Calibri Italic", "Calibri Italic", Font_latin);
    ("calibriz", "Calibri Bold Italic", "Calibri Bold Italic", Font_latin);
    ("cambria", "Cambria", "Cambria", Font_latin);
    ("cambriab", "Cambria Bold", "Cambria Bold", Font_latin);
    ("cambriai", "Cambria Italic", "Cambria Italic", Font_latin);
    ("cambriaz", "Cambria Bold Italic", "Cambria Bold Italic", Font_latin);
    ("georgia", "Georgia", "Georgia", Font_latin);
    ("georgiab", "Georgia Bold", "Georgia Bold", Font_latin);
    ("georgiai", "Georgia Italic", "Georgia Italic", Font_latin);
    ("georgiaz", "Georgia Bold Italic", "Georgia Bold Italic", Font_latin);
    ("consola", "Consolas", "Consolas", Font_latin);
    ("consolab", "Consolas Bold", "Consolas Bold", Font_latin);
    ("consolai", "Consolas Italic", "Consolas Italic", Font_latin);
    ("consolaz", "Consolas Bold Italic", "Consolas Bold Italic", Font_latin);
    ("cour", "Courier New", "Courier New", Font_latin);
    ("courbd", "Courier New Bold", "Courier New Bold", Font_latin);
    ("couri", "Courier New Italic", "Courier New Italic", Font_latin);
    ("courbi", "Courier New Bold Italic", "Courier New Bold Italic", Font_latin);
    ("verdana", "Verdana", "Verdana", Font_latin);
    ("verdanab", "Verdana Bold", "Verdana Bold", Font_latin);
    ("verdanai", "Verdana Italic", "Verdana Italic", Font_latin);
    ("verdanaz", "Verdana Bold Italic", "Verdana Bold Italic", Font_latin);
    ("tahoma", "Tahoma", "Tahoma", Font_latin);
    ("tahomabd", "Tahoma Bold", "Tahoma Bold", Font_latin);
    ("segoeui", "Segoe UI", "Segoe UI", Font_latin);
    ("segoeuib", "Segoe UI Bold", "Segoe UI Bold", Font_latin);
    ("segoeuii", "Segoe UI Italic", "Segoe UI Italic", Font_latin);
    ("segoeuiz", "Segoe UI Bold Italic", "Segoe UI Bold Italic", Font_latin);
    ("segoeuil", "Segoe UI Light", "Segoe UI Light", Font_latin);
    ("segoeuisl", "Segoe UI Semilight", "Segoe UI Semilight", Font_latin);
    ("trebuc", "Trebuchet MS", "Trebuchet MS", Font_latin);
    ("trebucbd", "Trebuchet MS Bold", "Trebuchet MS Bold", Font_latin);
    ("trebucit", "Trebuchet MS Italic", "Trebuchet MS Italic", Font_latin);
    ("trebucbi", "Trebuchet MS Bold Italic", "Trebuchet MS Bold Italic", Font_latin);
    ("candara", "Candara", "Candara", Font_latin);
    ("corbel", "Corbel", "Corbel", Font_latin);
    ("constan", "Constantia", "Constantia", Font_latin);
    ("pala", "Palatino Linotype", "Palatino Linotype", Font_latin);
    ("palab", "Palatino Linotype Bold", "Palatino Linotype Bold", Font_latin);
    ("palai", "Palatino Linotype Italic", "Palatino Linotype Italic", Font_latin);
    ("palabi", "Palatino Linotype Bold Italic", "Palatino Linotype Bold Italic", Font_latin);
    ("bookos", "Book Antiqua", "Book Antiqua", Font_latin);
    ("gothic", "Century Gothic", "Century Gothic", Font_latin);
    ("comic", "Comic Sans MS", "Comic Sans MS", Font_latin);
    ("comicbd", "Comic Sans MS Bold", "Comic Sans MS Bold", Font_latin);
    ("gara", "Garamond", "Garamond", Font_latin);
    ("cascadiacode", "Cascadia Code", "Cascadia Code", Font_latin);
    ("cascadiamono", "Cascadia Mono", "Cascadia Mono", Font_latin);
  ]

let font_builtin_display_name (base : string) : (string * string) option =
  match String.lowercase_ascii base with
  | "lxgwwenkai-regular" -> Some ("霞鹜文楷", "LXGW WenKai")
  | _ -> None

(** 当前字体路径对应的友好名称 *)
let font_display_name_for_path (path : string) : string =
  let lang = Locale.get_lang () in
  let base = String.lowercase_ascii (font_file_base path) in
  if norm_font_path path = norm_font_path Engine.default_font_path then begin
    let mapped = Hashtbl.find_opt font_name_table base in
    let default_name = Locale.tr "font.system_default" in
    match mapped with
    | Some (zh, en, _) ->
        let n = match lang with Locale.Zh -> zh | Locale.En -> en in
        if lang = Locale.Zh then default_name ^ "（" ^ n ^ "）"
        else default_name ^ " (" ^ n ^ ")"
    | None -> default_name
  end else
    match font_builtin_display_name (font_file_base path) with
    | Some (zh, en) ->
        let n = match lang with Locale.Zh -> zh | Locale.En -> en in
        let builtin = Locale.tr "font.builtin" in
        if lang = Locale.Zh then n ^ "（" ^ builtin ^ "）"
        else n ^ " (" ^ builtin ^ ")"
    | None ->
        (match Hashtbl.find_opt font_name_table base with
         | Some (zh, en, _) ->
             (match lang with Locale.Zh -> zh | Locale.En -> en)
         | None -> font_file_base path)

let build_font_choices () : font_choice list =
  let lang = Locale.get_lang () in
  let seen = Hashtbl.create 512 in
  let entries = ref [] in
  let add ~(name : string) ~(path : string) ~(group : int) ~(rank : int) =
    if Sys.file_exists path then begin
      let key = norm_font_path path in
      if not (Hashtbl.mem seen key) then begin
        Hashtbl.add seen key ();
        let base = String.lowercase_ascii (font_file_base path) in
        let extra =
          match Hashtbl.find_opt font_name_table base with
          | Some (zh, en, _) ->
              " " ^ String.lowercase_ascii zh ^ " " ^ String.lowercase_ascii en
          | None -> ""
        in
        let search =
          String.lowercase_ascii (base ^ " " ^ name ^ extra)
        in
        entries := { fc_name = name; fc_path = path; fc_group = group;
                     fc_search = search; fc_rank = rank } :: !entries
      end
    end
  in
  (* 推荐：系统默认 *)
  add ~name:(font_display_name_for_path Engine.default_font_path)
    ~path:Engine.default_font_path ~group:0 ~rank:0;
  (* 推荐：数据目录中已复制/安装的内置字体 *)
  let fonts_dir = Filename.concat (Engine.get_data_dir ()) "fonts" in
  if Sys.file_exists fonts_dir && Sys.is_directory fonts_dir then begin
    try
      let files =
        Sys.readdir fonts_dir |> Array.to_list
        |> List.filter (fun f ->
             let lower = String.lowercase_ascii f in
             Filename.check_suffix lower ".ttf"
             || Filename.check_suffix lower ".ttc"
             || Filename.check_suffix lower ".otf")
        |> List.sort String.compare
      in
      List.iteri (fun i f ->
        let path = Filename.concat fonts_dir f in
        let base = font_file_base path in
        match font_builtin_display_name base with
        | Some (zh, en) ->
            let n = match lang with Locale.Zh -> zh | Locale.En -> en in
            let builtin = Locale.tr "font.builtin" in
            let name =
              if lang = Locale.Zh then n ^ "（" ^ builtin ^ "）"
              else n ^ " (" ^ builtin ^ ")"
            in
            add ~name ~path ~group:0 ~rank:(1 + i)
        | None ->
            (* 仅推荐明确支持的内置字体，忽略数据目录中历史残留/其它字体 *)
            ()
      ) files
    with Sys_error _ -> ()
  end;
  (* 系统字体：已映射的按友好名称显示并归入中文/常用西文分组，其余仅用于搜索 *)
  Engine.list_system_fonts () |> List.iter (fun (base, path) ->
    let lower = String.lowercase_ascii base in
    match Hashtbl.find_opt font_name_table lower with
    | Some (zh, en, cat) ->
        let name = match lang with Locale.Zh -> zh | Locale.En -> en in
        let group =
          match cat with
          | Font_cjk -> 1
          | Font_latin -> 2
          | Font_other -> 3
        in
        let rank =
          match Hashtbl.find_opt font_rank_table lower with
          | Some r -> r
          | None -> 1000
        in
        add ~name ~path ~group ~rank
    | None -> add ~name:base ~path ~group:3 ~rank:10000
  );
  List.sort (fun a b ->
    let c = compare a.fc_group b.fc_group in
    if c <> 0 then c
    else
      let c = compare a.fc_rank b.fc_rank in
      if c <> 0 then c else String.compare a.fc_name b.fc_name
  ) !entries

(** 在预览画布上以指定字体渲染一行示例文字 *)
let render_font_preview (canvas : Engine.canvas) ~(path : string) ~(text : string)
    ~(text_rgb : int * int * int) ~(bg_rgb : int * int * int) : unit =
  let (br, bg, bb) = bg_rgb in
  let (tr, tg, tb) = text_rgb in
  Engine.set_canvas_bg canvas br bg bb;
  let font =
    try Engine.open_font ~size:20 path
    with _ -> Engine.open_font ~size:20 Engine.default_font_path
  in
  let max_w = max 60 (canvas.Engine.width - 24) in
  let vp_h = max 24 (canvas.Engine.height - 12) in
  let lines = Engine.layout_text font ~max_width:max_w text in
  let lines =
    match Engine.paginate ~lines ~viewport_height:vp_h with
    | p :: _ -> p.Engine.lines
    | [] -> []
  in
  let page = { Engine.lines; total_height = 0 } in
  Engine.render_page ~x0:12 ~y0:6 canvas font page
    (Tsdl.Sdl.Color.create ~r:tr ~g:tg ~b:tb ~a:255)

(** 显示字体选择弹窗：搜索框 + 实时预览 + 分组字体列表 + 当前字体标记 *)
let show_font_chooser () =
  let open Bogue in
  let c = dialog_colors () in
  let choices = build_font_choices () in
  if choices = [] then
    File.select_file "C:/Windows/Fonts" (fun path -> apply_font path)
  else begin
    let theme_mode =
      match !kernel_ref with
      | Some k -> (Kernel.get_ctx k).Plugin_intf.theme
      | None -> `Light
    in
    let theme = Styles.get_theme theme_mode in
    let preview_bg = theme.Styles.bg_color in
    let preview_fg = theme.Styles.text_color in
    let current_path = reader_font_path () in
    let current_norm = norm_font_path current_path in
    let content_w = 440 in
    let row_w = 420 in
    let preview_h = 62 in
    let list_h = 286 in
    let active = ref true in
    let search_timeout : Timeout.t option ref = ref None in
    let cancel_search () =
      (match !search_timeout with
       | Some t -> Timeout.cancel t
       | None -> ());
      search_timeout := None
    in
    (* 实时预览：鼠标移到字体项上时更新 *)
    let preview_canvas =
      Engine.create_canvas ~width:content_w ~height:preview_h ()
    in
    let update_preview path =
      if !active then
        try
          render_font_preview preview_canvas ~path
            ~text:(Locale.tr "font.preview")
            ~text_rgb:preview_fg ~bg_rgb:preview_bg
        with _ -> ()
    in
    update_preview current_path;
    (* 字体列表项：当前字体用圆点与高亮底色标记，悬停更新预览 *)
    let make_row (e : font_choice) : Layout.t =
      let is_current = norm_font_path e.fc_path = current_norm in
      let display = (if is_current then "● " else "  ") ^ e.fc_name in
      let fg = if is_current then c.dc_accent else c.dc_text in
      let bg_off = if is_current then c.dc_selected else c.dc_card in
      let bg_over =
        if is_current then c.dc_selected_hover else c.dc_hover
      in
      let btn =
        Widget.button ~kind:Button.Trigger
          ~label:(Label.create ~size:14 ~align:Draw.Min
                    ~fg:(Draw.opaque fg) display)
          ~bg_off:(Style.opaque_bg bg_off)
          ~bg_on:(Style.opaque_bg c.dc_press)
          ~bg_over:(Some (Style.opaque_bg bg_over))
          ~border_color:(Draw.opaque c.dc_line)
          ~action:(fun _ ->
            close_modal ();
            apply_font e.fc_path)
          e.fc_name
      in
      Widget.add_connection btn
        (Widget.connect_main btn btn
           (fun _ _ _ -> update_preview e.fc_path)
           [Trigger.mouse_enter]);
      Layout.resident ~w:row_w ~h:28 btn
    in
    let make_section key =
      Layout.resident ~w:row_w ~h:24
        (Widget.label ~size:12 ~align:Draw.Min
           ~fg:(Draw.opaque c.dc_muted) (Locale.tr key))
    in
    let make_spacer h = Layout.empty ~w:row_w ~h () in
    let make_clip (query : string) : Layout.t =
      let q = String.lowercase_ascii (String.trim query) in
      let rows =
        if q <> "" then begin
          let matched =
            List.filter (fun e -> contains_sub_ci e.fc_search q) choices
          in
          if matched = [] then
            [ Layout.resident ~w:row_w ~h:44
                (Widget.label ~size:13 ~align:Draw.Min
                   ~fg:(Draw.opaque c.dc_muted)
                   (Locale.tr "font.no_match")) ]
          else
            make_section "font.group_search" :: List.map make_row matched
        end else begin
          let group_items g key =
            let es = List.filter (fun e -> e.fc_group = g) choices in
            if es = [] then []
            else make_section key :: List.map make_row es
          in
          let rec join = function
            | [] -> []
            | [x] -> x
            | x :: rest -> x @ (make_spacer 4 :: join rest)
          in
          let groups =
            [ group_items 0 "font.group_recommended";
              group_items 1 "font.group_cjk";
              group_items 2 "font.group_latin" ]
            |> List.filter (fun l -> l <> [])
          in
          join groups
        end
      in
      let content = Layout.tower ~name:"font_list" ~sep:2 ~margins:4 rows in
      Layout.make_clip ~w:content_w ~h:list_h ~scrollbar:true content
    in
    let search_changed : (unit -> unit) ref = ref (fun () -> ()) in
    let search_input =
      Input_field.create ~font_size:14 ~width:content_w ~height:30
        ~prompt:(Locale.tr "font.search_placeholder")
        ~bg_rgb:c.dc_input_bg ~fg_rgb:c.dc_text ~prompt_rgb:c.dc_muted
        ~border_rgb:c.dc_input_border ~max_chars:40
        ~on_change:(fun _ -> !search_changed ())
        ""
    in
    let host = Layout.tower ~name:"font_list_host" ~sep:0 ~hmargin:0 ~vmargin:0
        [ make_clip "" ] in
    Layout.disable_resize host;
    let current_clip = ref (List.hd (Layout.get_rooms host)) in
    let refresh_list () =
      if !active then
        try
          let query = Input_field.get_text search_input in
          let new_clip = make_clip query in
          if Layout.replace_room ~by:new_clip !current_clip then
            current_clip := new_clip
        with _ -> ()
    in
    search_changed := (fun () ->
      if !active then begin
        cancel_search ();
        search_timeout := Some (Timeout.add 80 (fun () ->
          search_timeout := None;
          refresh_list ()))
      end);
    let title =
      Layout.resident ~w:content_w ~h:26
        (Widget.label ~size:18 ~align:Draw.Min
           ~fg:(Draw.opaque c.dc_text) (Locale.tr "font.select"))
    in
    let current_label =
      Layout.resident ~w:content_w ~h:18
        (Widget.label ~size:12 ~align:Draw.Min
           ~fg:(Draw.opaque c.dc_muted)
           (Locale.tr "font.current" ^ font_display_name_for_path current_path))
    in
    let search_room =
      match Input_field.layout search_input with
      | Some r -> r
      | None -> Layout.empty ~w:content_w ~h:30 ()
    in
    let preview_room =
      Layout.resident ~w:content_w ~h:preview_h (Engine.widget preview_canvas)
    in
    let cancel_btn =
      make_dialog_button ~w:96 ~h:30 ~text:(Locale.tr "font.cancel")
        ~primary:false ~action:(fun () -> close_modal ())
    in
    let footer =
      Layout.flat ~name:"font_footer" ~sep:0 ~margins:0 [
        Layout.empty ~w:(content_w - 96) ~h:30 ();
        cancel_btn;
      ]
    in
    let popup =
      Layout.tower ~name:"font_popup" ~sep:8 ~hmargin:16 ~vmargin:14
        ~align:Draw.Min ~background:(dialog_card_background c) [
        title;
        current_label;
        dialog_separator ~w:content_w ~color:c.dc_line;
        preview_room;
        search_room;
        host;
        footer;
      ]
    in
    show_modal
      ~on_close:(fun () -> active := false; cancel_search ())
      popup
  end

(* ── 帮助 / 关于弹窗 ── *)
