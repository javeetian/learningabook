(** 多语言后备字体渲染与 CJK 文本换行：
    默认 UI 字体缺少字形时（如韩文）按字符选择 Arial Unicode / Malgun Gothic 等后备字体，
    供翻译结果/历史、笔记卡片和编辑器复用。 *)

(** 判断一个 Unicode 码点是否按全角（宽字符）计宽 *)
let uchar_is_wide (u : Uchar.t) =
  let c = Uchar.to_int u in
  (c >= 0x1100 && c <= 0x115F)
  || (c >= 0x2E80 && c <= 0x303E)
  || (c >= 0x3041 && c <= 0x33FF)
  || (c >= 0x3400 && c <= 0x4DBF)
  || (c >= 0x4E00 && c <= 0x9FFF)
  || (c >= 0xA000 && c <= 0xA4CF)
  || (c >= 0xAC00 && c <= 0xD7A3)
  || (c >= 0xF900 && c <= 0xFAFF)
  || (c >= 0xFE30 && c <= 0xFE4F)
  || (c >= 0xFF00 && c <= 0xFF60)
  || (c >= 0xFFE0 && c <= 0xFFE6)
  || (c >= 0x20000 && c <= 0x3FFFD)

(** Bogue 的 Text_display 只在空格/换行处断行，连续中文会被裁掉。
    这里按半角宽度估算，在宽字符后插入换行；英文仍交给 Bogue 按空格换行。 *)
let wrap_cjk ~(max_units : int) (text : string) : string =
  let buf = Buffer.create (String.length text + (String.length text / 8)) in
  let units = ref 0 in
  let i = ref 0 in
  let n = String.length text in
  while !i < n do
    let dec = String.get_utf_8_uchar text !i in
    let u = Uchar.utf_decode_uchar dec in
    let len = Uchar.utf_decode_length dec in
    let ch = String.sub text !i len in
    if ch = "\n" then begin
      Buffer.add_char buf '\n';
      units := 0
    end else begin
      Buffer.add_string buf ch;
      let wide = uchar_is_wide u in
      units := !units + (if wide then 2 else 1);
      let next_is_newline =
        !i + len < n && text.[!i + len] = '\n' in
      if !units >= max_units
         && (wide || ch = " " || ch = "\t")
         && not next_is_newline
      then begin
        Buffer.add_char buf '\n';
        units := 0
      end
    end;
    i := !i + len
  done;
  Buffer.contents buf

(* ── 翻译文本字体回退：默认 UI 字体（如微软雅黑）不含韩文音节，
   翻译结果/历史等按字符选择后备字体（Arial Unicode / Malgun Gothic 等） ── *)

let fallback_path_key (p : string) : string =
  let b = Buffer.create (String.length p) in
  String.iter (fun ch ->
    Buffer.add_char b (if ch = '\\' then '/' else Char.lowercase_ascii ch)) p;
  Buffer.contents b

let fallback_font_paths : string list Lazy.t = lazy (
  let candidates = [
    (* Windows：Arial Unicode 同时覆盖简繁中文、日文、韩文与西里尔文 *)
    "C:/Windows/Fonts/ARIALUNI.ttf";
    "C:/Windows/Fonts/malgun.ttf";
    "C:/Windows/Fonts/malgunbd.ttf";
    "C:/Windows/Fonts/YuGothR.ttc";
    "C:/Windows/Fonts/msjh.ttc";
    "C:/Windows/Fonts/msgothic.ttc";
    (* Windows：阿拉伯文/泰文/印地文等后备字体 *)
    "C:/Windows/Fonts/tahoma.ttf";
    "C:/Windows/Fonts/LeelawUI.ttf";
    "C:/Windows/Fonts/Nirmala.ttf";
    "C:/Windows/Fonts/segoeui.ttf";
    (* macOS *)
    "/System/Library/Fonts/Supplemental/Arial Unicode.ttf";
    "/System/Library/Fonts/AppleSDGothicNeo.ttc";
    "/System/Library/Fonts/Supplemental/AppleGothic.ttf";
    "/System/Library/Fonts/Hiragino Sans GB.ttc";
    (* Linux *)
    "/usr/share/fonts/opentype/noto/NotoSansCJK-Regular.ttc";
    "/usr/share/fonts/truetype/noto/NotoSansCJK-Regular.ttc";
    "/usr/share/fonts/truetype/unfonts-core/UnDotum.ttf";
    "/usr/share/fonts/truetype/nanum/NanumGothic.ttf";
  ] in
  let primary = fallback_path_key Engine.default_font_path in
  let seen = Hashtbl.create 8 in
  List.filter (fun p ->
    if not (Sys.file_exists p) then false
    else
      let np = fallback_path_key p in
      if np = primary || Hashtbl.mem seen np then false
      else begin
        Hashtbl.add seen np ();
        true
      end
  ) candidates)

let fallback_font_cache : (string * int, Engine.font) Hashtbl.t =
  Hashtbl.create 16
let fallback_font_failed : (string * int, bool) Hashtbl.t =
  Hashtbl.create 16

let get_fallback_font (path : string) (size : int) : Engine.font option =
  match Hashtbl.find_opt fallback_font_cache (path, size) with
  | Some f -> Some f
  | None ->
      if Hashtbl.mem fallback_font_failed (path, size) then None
      else
        (try
           let f = Engine.open_font ~size path in
           Hashtbl.add fallback_font_cache (path, size) f;
           Some f
         with _ ->
           Hashtbl.add fallback_font_failed (path, size) true;
           None)

let fallback_primary_font (size : int) : Engine.font option =
  get_fallback_font Engine.default_font_path size

let translate_glyph_support_cache : (int * int, bool) Hashtbl.t =
  Hashtbl.create 4096

let font_has_glyph (f : Engine.font) (cp : int) : bool =
  if cp < 128 then true
  else
    match Hashtbl.find_opt translate_glyph_support_cache (f.Engine.id, cp) with
    | Some b -> b
    | None ->
        let b =
          try Tsdl_ttf.Ttf.glyph_is_provided f.Engine.ttf cp
          with _ -> true
        in
        Hashtbl.replace translate_glyph_support_cache (f.Engine.id, cp) b;
        b

let utf8_codepoint_list (s : string) : (int * string) list =
  let n = String.length s in
  let rec loop i acc =
    if i >= n then List.rev acc
    else begin
      let dec = String.get_utf_8_uchar s i in
      let len = max 1 (Uchar.utf_decode_length dec) in
      let len = min len (n - i) in
      let sub = String.sub s i len in
      let cp =
        if Uchar.utf_decode_is_valid dec
        then Uchar.to_int (Uchar.utf_decode_uchar dec)
        else 0xFFFD
      in
      loop (i + len) ((cp, sub) :: acc)
    end
  in
  loop 0 []

let fallback_display_fonts (size : int) : Engine.font option * Engine.font list =
  match fallback_primary_font size with
  | None -> (None, [])
  | Some primary ->
      let fallbacks =
        List.filter_map (fun path ->
          match get_fallback_font path size with
          | Some f when f.Engine.id <> primary.Engine.id -> Some f
          | _ -> None) (Lazy.force fallback_font_paths)
      in
      (Some primary, fallbacks)

(** 为单行 Bogue Label 选择能完整覆盖文本的后备字体；默认字体已覆盖时返回 None *)
let choose_label_font_for_text ~(size : int) (text : string)
    : Bogue.Label.font option =
  match fallback_display_fonts size with
  | None, _ -> None
  | Some primary, _fallbacks ->
      let cps =
        utf8_codepoint_list text |> List.map fst
        |> List.filter (fun cp -> cp >= 128)
      in
      if cps = [] || List.for_all (font_has_glyph primary) cps then None
      else begin
        let missing f =
          List.length (List.filter (fun cp -> not (font_has_glyph f cp)) cps)
        in
        let m_primary = missing primary in
        let cands =
          List.filter_map (fun path ->
            match get_fallback_font path size with
            | None -> None
            | Some f -> Some (missing f, path)) (Lazy.force fallback_font_paths)
        in
        let best =
          List.fold_left (fun acc (m, p) ->
            match acc with
            | None -> Some (m, p)
            | Some (bm, _) when m < bm -> Some (m, p)
            | _ -> acc) None cands
        in
        match best with
        | Some (m, path) when m < m_primary ->
            Some (Bogue.Label.font_from_file path)
        | _ -> None
      end

(** 为 Engine 字体（笔记编辑器等）选择能覆盖文本的后备字体 *)
let choose_engine_font_for_text ~(size : int) ~(primary_path : string)
    (text : string) : Engine.font =
  let primary =
    try Engine.open_font ~size primary_path
    with _ ->
      (try Engine.open_font ~size Engine.default_font_path
       with _ -> Engine.open_font ~size primary_path)
  in
  let cps =
    utf8_codepoint_list text |> List.map fst
    |> List.filter (fun cp -> cp >= 128)
  in
  if cps = [] || List.for_all (font_has_glyph primary) cps then primary
  else begin
    let missing f =
      List.length (List.filter (fun cp -> not (font_has_glyph f cp)) cps)
    in
    let m_primary = missing primary in
    let cands =
      List.filter_map (fun path ->
        match get_fallback_font path size with
        | None -> None
        | Some f -> Some (missing f, path)) (Lazy.force fallback_font_paths)
    in
    let best =
      List.fold_left (fun acc (m, p) ->
        match acc with
        | None -> Some (m, p)
        | Some (bm, _) when m < bm -> Some (m, p)
        | _ -> acc) None cands
    in
    match best with
    | Some (m, path) when m < m_primary ->
        (match get_fallback_font path size with
         | Some f -> f
         | None -> primary)
    | _ -> primary
  end

let make_fallback_label ?(align = Bogue.Draw.Center) ~size ~fg (text : string) =
  match choose_label_font_for_text ~size text with
  | Some font -> Bogue.Widget.label ~size ~align ~fg ~font text
  | None -> Bogue.Widget.label ~size ~align ~fg text

(** 在 Sdl_area 中按字符集混合后备字体绘制一行文字，用于翻译结果/历史正文 *)
let draw_fallback_text_line ?(x_off = 0) ?(y_off = 0)
    (renderer : Tsdl.Sdl.renderer)
    ~(size : int) ~(line_h : int) ~(fg : int * int * int) (text : string) : unit =
  match fallback_display_fonts size with
  | None, _ -> ()
  | Some primary, fallbacks ->
      let pick_font cp =
        if cp < 128 then primary
        else if font_has_glyph primary cp then primary
        else
          match List.find_opt (fun f -> font_has_glyph f cp) fallbacks with
          | Some f -> f
          | None -> primary
      in
      let runs = ref [] in
      let cur_font = ref None in
      let buf = Buffer.create 64 in
      let flush_run () =
        match !cur_font with
        | Some f when Buffer.length buf > 0 ->
            runs := (f, Buffer.contents buf) :: !runs;
            Buffer.clear buf
        | _ -> ()
      in
      List.iter (fun (cp, sub) ->
        let f = pick_font cp in
        (match !cur_font with
         | Some cf when cf.Engine.id = f.Engine.id -> ()
         | Some _ ->
             flush_run ();
             cur_font := Some f
         | None -> cur_font := Some f);
        Buffer.add_string buf sub) (utf8_codepoint_list text);
      flush_run ();
      let runs = List.rev !runs in
      let ascent f =
        try Tsdl_ttf.Ttf.font_ascent f.Engine.ttf with _ -> size
      in
      let font_height f =
        try Tsdl_ttf.Ttf.font_height f.Engine.ttf with _ -> line_h
      in
      let baseline = y_off + (line_h - font_height primary) / 2 + ascent primary in
      let (r, g, b) = fg in
      let color = Tsdl.Sdl.Color.create ~r ~g ~b ~a:255 in
      let x = ref x_off in
      List.iter (fun (f, s) ->
        match Tsdl_ttf.Ttf.render_utf8_blended f.Engine.ttf s color with
        | Ok surface ->
            (match Tsdl.Sdl.create_texture_from_surface renderer surface with
             | Ok tex ->
                 (match Tsdl.Sdl.query_texture tex with
                  | Ok (_, _, (tw, th)) ->
                      let y = baseline - ascent f in
                      let dst =
                        Tsdl.Sdl.Rect.create ~x:!x ~y ~w:tw ~h:th
                      in
                      ignore (Tsdl.Sdl.render_copy renderer tex ~dst);
                      x := !x + tw
                  | Error _ -> ());
                 Tsdl.Sdl.destroy_texture tex
             | Error _ -> ());
            Tsdl.Sdl.free_surface surface
        | Error _ -> ()) runs

(** 构建多行文本 Sdl_area 控件（卡片等需要点击连接而无法用单行 Label 的场景） *)
let build_fallback_text_widget ~(w : int) ~(h : int) ~(size : int)
    ~(line_h : int) ~(fg : int * int * int) ~(bg : int * int * int)
    (wrapped : string) : Bogue.Widget.t =
  let open Bogue in
  let widget =
    Widget.sdl_area ~w ~h ~style:(Style.of_bg (Style.opaque_bg bg)) ()
  in
  let area = Widget.get_sdl_area widget in
  Sdl_area.clear area;
  Sdl_area.add area ~name:"fallback_text" (fun renderer ->
    let lines = String.split_on_char '
' wrapped in
    List.iteri (fun i line ->
      if line <> "" then
        draw_fallback_text_line ~y_off:(i * line_h) renderer
          ~size ~line_h ~fg line) lines);
  Sdl_area.update area;
  widget

(** 与 wrapped_label_rooms 相同的换行方式，但每行用支持字符回退的 Sdl_area 绘制 *)
let wrapped_fallback_label_rooms ~(w : int) ~(size : int) ~(line_h : int)
    ~(fg : int * int * int) ~(bg : int * int * int) (text : string)
    : Bogue.Layout.t list =
  let open Bogue in
  let max_units = max 16 (w / 8) in
  let wrapped = wrap_cjk ~max_units text in
  let lines =
    String.split_on_char '\n' wrapped |> List.filter (fun l -> l <> "")
  in
  List.map (fun line ->
    let widget =
      Widget.sdl_area ~w ~h:line_h
        ~style:(Style.of_bg (Style.opaque_bg bg)) ()
    in
    let area = Widget.get_sdl_area widget in
    Sdl_area.clear area;
    Sdl_area.add area ~name:"fallback_text" (fun renderer ->
      draw_fallback_text_line renderer ~size ~line_h ~fg line);
    Sdl_area.update area;
    Layout.resident ~w ~h:line_h widget
  ) lines
