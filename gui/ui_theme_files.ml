(** 本地主题文件与自定义主题持久化（JSON 文件 / SQLite 设置）。 *)

open Ui_colors

(* ── 本地主题文件（导出/导入） ── *)

let custom_theme_file_dir () : string =
  let dir = Filename.concat (Engine.get_data_dir ()) "themes" in
  let rec mkdir_p p =
    if Sys.file_exists p then ()
    else begin
      let parent = Filename.dirname p in
      if parent <> p then mkdir_p parent;
      (try Unix.mkdir p 0o755 with _ -> ())
    end
  in
  mkdir_p dir;
  dir

let safe_theme_file_stem (name : string) : string =
  let buf = Buffer.create (String.length name) in
  String.iter (fun ch ->
    let code = Char.code ch in
    if code < 32 || List.mem ch ['/'; '\\'; ':'; '*'; '?'; '"'; '<'; '>'; '|']
    then Buffer.add_char buf '_'
    else Buffer.add_char buf ch
  ) name;
  let s = String.trim (Buffer.contents buf) in
  let s = if s = "" then "theme" else s in
  let n = ref (String.length s) in
  while !n > 0 && (s.[!n - 1] = '.' || s.[!n - 1] = ' ') do decr n done;
  let s = if !n = 0 then "theme" else String.sub s 0 !n in
  if String.length s > 80 then String.sub s 0 80 else s

let theme_file_path (name : string) : string =
  Filename.concat (custom_theme_file_dir ())
    (safe_theme_file_stem name ^ ".json")

let custom_theme_file_json ~(name : string) (th : Styles.theme) : Yojson.Basic.t =
  `Assoc [
    ("type", `String "learningabook-theme");
    ("version", `Int 1);
    ("name", `String name);
    ("bg", `String (hex_of_rgb th.Styles.bg_color));
    ("text", `String (hex_of_rgb th.Styles.text_color));
    ("sidebar", `String (hex_of_rgb th.Styles.sidebar_bg));
    ("accent", `String (hex_of_rgb th.Styles.accent_color));
  ]

let save_theme_file ~(name : string) (th : Styles.theme) : unit =
  try
    let path = theme_file_path name in
    let oc = open_out_bin path in
    output_string oc
      (Yojson.Basic.pretty_to_string (custom_theme_file_json ~name th));
    output_char oc '\n';
    close_out oc
  with e ->
    Printf.eprintf "[Theme] save file failed: %s\n%!" (Printexc.to_string e)

let delete_theme_file (name : string) : unit =
  try Sys.remove (theme_file_path name) with _ -> ()

let read_theme_file (path : string) : (string * Styles.theme) option =
  try
    let ic = open_in_bin path in
    let n = in_channel_length ic in
    let content = really_input_string ic n in
    close_in ic;
    match Yojson.Basic.from_string content with
    | `Assoc fields ->
        let str_keys keys =
          List.find_map (fun k ->
            match List.assoc_opt k fields with
            | Some (`String v) -> Some v
            | _ -> None) keys
        in
        let fallback_name =
          let base = Filename.basename path in
          let base =
            try Filename.chop_extension base with Invalid_argument _ -> base
          in
          if base = "" then "Imported Theme" else base
        in
        let name =
          match str_keys ["name"] with
          | Some n when String.trim n <> "" -> String.trim n
          | _ -> fallback_name
        in
        (match str_keys ["bg"; "bg_color"],
               str_keys ["text"; "text_color"],
               str_keys ["sidebar"; "sidebar_bg"],
               str_keys ["accent"; "accent_color"] with
         | Some bg_s, Some tx_s, Some side_s, Some ac_s ->
             (match parse_hex_color bg_s, parse_hex_color tx_s,
                    parse_hex_color side_s, parse_hex_color ac_s with
              | Some bg, Some text, Some side, Some accent ->
                  let th : Styles.theme =
                    { Styles.bg_color = bg;
                      text_color = text;
                      accent_color = accent;
                      sidebar_bg = side;
                      statusbar_bg = side;
                      highlight_colors =
                        (Styles.get_custom_theme ()).Styles.highlight_colors }
                  in
                  Some (name, th)
              | _ -> None)
         | _ -> None)
    | _ -> None
  with _ -> None

let save_custom_themes (db : Db.t) =
  let entries =
    List.map (fun (e : Styles.custom_theme_entry) ->
      let th = e.Styles.ct_theme in
      `Assoc [
        ("id", `Int e.Styles.ct_id);
        ("name", `String e.Styles.ct_name);
        ("bg", `String (hex_of_rgb th.Styles.bg_color));
        ("text", `String (hex_of_rgb th.Styles.text_color));
        ("sidebar", `String (hex_of_rgb th.Styles.sidebar_bg));
        ("accent", `String (hex_of_rgb th.Styles.accent_color));
      ]
    ) (Styles.get_custom_themes ())
  in
  Db.save_setting db "custom_themes"
    (Yojson.Basic.to_string (`List entries));
  List.iter (fun (e : Styles.custom_theme_entry) ->
      save_theme_file ~name:e.Styles.ct_name e.Styles.ct_theme
    ) (Styles.get_custom_themes ())

let parse_custom_theme_entry (json : Yojson.Basic.t)
    : Styles.custom_theme_entry option =
  match json with
  | `Assoc fields ->
      let str k = match List.assoc_opt k fields with
        | Some (`String s) -> Some s | _ -> None in
      let int k = match List.assoc_opt k fields with
        | Some (`Int n) -> Some n | _ -> None in
      (match int "id", str "name", str "bg", str "text",
             str "sidebar", str "accent" with
       | Some id, Some name, Some bg_s, Some tx_s, Some side_s, Some ac_s ->
           (match parse_hex_color bg_s, parse_hex_color tx_s,
                  parse_hex_color side_s, parse_hex_color ac_s with
            | Some bg, Some text, Some side, Some accent ->
                let th : Styles.theme =
                  { Styles.bg_color = bg;
                    text_color = text;
                    accent_color = accent;
                    sidebar_bg = side;
                    statusbar_bg = side;
                    highlight_colors =
                      (Styles.get_custom_theme ()).Styles.highlight_colors }
                in
                Some { Styles.ct_id = id; ct_name = name; ct_theme = th }
            | _ -> None)
       | _ -> None)
  | _ -> None

let load_custom_theme_colors (db : Db.t) =
  match Db.load_setting db "custom_themes" with
  | Some raw ->
      let entries =
        try
          match Yojson.Basic.from_string raw with
          | `List items -> List.filter_map parse_custom_theme_entry items
          | _ -> []
        with _ -> []
      in
      Styles.set_custom_themes entries;
      List.iter (fun (e : Styles.custom_theme_entry) ->
          save_theme_file ~name:e.Styles.ct_name e.Styles.ct_theme
        ) entries;
      (match Db.load_setting db "custom_selected" with
       | Some s ->
           (match int_of_string_opt s with
            | Some id -> Styles.set_active_custom_theme id
            | None -> ())
       | None -> ());
      if Styles.get_active_custom_id () = None && entries <> [] then
        Styles.set_active_custom_theme (List.hd entries).Styles.ct_id
  | None ->
      (* 兼容旧版仅保存单个自定义主题的 custom_* 设置 *)
      let keys = ["custom_bg"; "custom_text"; "custom_sidebar"; "custom_accent"] in
      let has_old = List.exists (fun k -> Db.load_setting db k <> None) keys in
      let theme_setting = Db.load_setting db "theme" in
      if has_old || theme_setting = Some "custom" then begin
        let th_default = Styles.default_custom_theme in
        let get key default =
          match Db.load_setting db key with
          | Some s ->
              (match parse_hex_color s with Some c -> c | None -> default)
          | None -> default
        in
        let bg = get "custom_bg" th_default.Styles.bg_color in
        let text = get "custom_text" th_default.Styles.text_color in
        let accent = get "custom_accent" th_default.Styles.accent_color in
        let side = get "custom_sidebar" th_default.Styles.sidebar_bg in
        let th : Styles.theme =
          { Styles.bg_color = bg; text_color = text; accent_color = accent;
            sidebar_bg = side; statusbar_bg = side;
            highlight_colors = th_default.Styles.highlight_colors }
        in
        let entry =
          { Styles.ct_id = 1;
            ct_name = Locale.tr "custom.default_name";
            ct_theme = th }
        in
        Styles.set_custom_themes [entry];
        Styles.set_active_custom_theme 1;
        save_custom_themes db
      end else begin
        Styles.set_custom_themes [];
        Styles.clear_active_custom_theme ()
      end
