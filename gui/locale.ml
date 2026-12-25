(** 国际化 / i18n 模块

    从 JSON 文件加载翻译，根据当前语言返回对应字符串。
    界面语言代码与翻译目标语言一致（如 zh-CN / zh-TW / en / ja / ...），
    翻译文件放在 assets/i18n/<代码>.json；缺失键回退英文，再回退键名本身。
    可通过 settings 表持久化语言偏好。

    API:
      type lang = string                 (* BCP-47 风格语言代码，如 "zh-CN"、"ja" *)
      val tr  : string -> string         (* 简单键查找 *)
      val set_lang : lang -> unit
      val get_lang : unit -> lang
      val load_from_dir : string -> unit (* 从目录加载所有 JSON 翻译文件 *)
      val lang_to_string : lang -> string
      val lang_from_string : string -> lang
      val native_language_name : string -> string
      val is_chinese : unit -> bool
*)

type lang = string

let default_lang : lang = "en"

(** 当前语言 *)
let current_lang : lang ref = ref default_lang

(** 所有已加载语言表：语言代码 -> (key -> text) *)
let tables : (string, (string, string) Hashtbl.t) Hashtbl.t = Hashtbl.create 64

(** 英文翻译表（默认回退） *)
let en_table : (string, string) Hashtbl.t = Hashtbl.create 512

(** 把 BCP-47/别名规范化为本项目使用的语言代码 *)
let normalize_lang_code (raw : string) : string =
  let low = String.lowercase_ascii (String.trim raw) in
  let low = String.map (fun c -> if c = '_' then '-' else c) low in
  match low with
  | "" -> default_lang
  | "zh" | "zh-cn" | "zh-hans" | "zh-sg" -> "zh-CN"
  | "zh-tw" | "zh-hant" | "zh-hk" | "zh-mo" -> "zh-TW"
  | "en-us" | "en-gb" | "en-au" | "en-ca" | "en-in" -> "en"
  | "pt-br" | "pt-pt" -> "pt"
  | "nb" | "nn" -> "no"
  | "iw" -> "he"
  | other -> other

let set_lang (l : lang) =
  current_lang := normalize_lang_code l

let get_lang () = !current_lang

let lang_to_string (l : lang) : string = normalize_lang_code l

let lang_from_string (s : string) : lang = normalize_lang_code s

let is_chinese () =
  let l = !current_lang in
  String.length l >= 2 && String.sub l 0 2 = "zh"

(** 各语言的本族语显示名（语言选择弹窗与语言名称展示用） *)
let native_names : (string * string) list = [
  ("zh-CN", "简体中文");
  ("zh-TW", "繁體中文");
  ("en", "English");
  ("ja", "日本語");
  ("ko", "한국어");
  ("fr", "Français");
  ("de", "Deutsch");
  ("es", "Español");
  ("ru", "Русский");
  ("ar", "العربية");
  ("pt", "Português");
  ("it", "Italiano");
  ("nl", "Nederlands");
  ("pl", "Polski");
  ("tr", "Türkçe");
  ("uk", "Українська");
  ("vi", "Tiếng Việt");
  ("th", "ไทย");
  ("id", "Bahasa Indonesia");
  ("ms", "Bahasa Melayu");
  ("hi", "हिन्दी");
  ("bn", "বাংলা");
  ("fa", "فارسی");
  ("he", "עברית");
  ("el", "Ελληνικά");
  ("sv", "Svenska");
  ("no", "Norsk");
  ("da", "Dansk");
  ("fi", "Suomi");
  ("cs", "Čeština");
  ("hu", "Magyar");
  ("ro", "Română");
  ("bg", "Български");
  ("sk", "Slovenčina");
  ("sl", "Slovenščina");
  ("hr", "Hrvatski");
  ("sr", "Српски");
  ("lt", "Lietuvių");
  ("lv", "Latviešu");
  ("et", "Eesti");
  ("ca", "Català");
  ("sw", "Kiswahili");
  ("af", "Afrikaans");
  ("sq", "Shqip");
  ("mk", "Македонски");
  ("is", "Íslenska");
  ("ga", "Gaeilge");
  ("cy", "Cymraeg");
]

let native_language_name (code : string) : string =
  let norm = normalize_lang_code code in
  match List.assoc_opt norm native_names with
  | Some name -> name
  | None -> String.uppercase_ascii norm


(** ── RTL 文本可视化（阿拉伯文/波斯文/希伯来文）──
    项目使用的 SDL_ttf 传统 RenderUTF8 接口不会自动做阿拉伯文连写与双向重排；
    这里对 UI 文本做轻量处理：阿拉伯字母按上下文映射到 Unicode 表现形式
    （Arabic Presentation Forms），再按基础方向对 RTL/LTR 片段重排。
    仅用于界面显示文本，不影响数据/导出内容。 *)

let is_rtl_lang (code : string) : bool =
  let c = normalize_lang_code code in
  c = "ar" || c = "fa" || c = "he"

let rtl_utf8_decode (s : string) : int list =
  let n = String.length s in
  let rec loop i acc =
    if i >= n then List.rev acc
    else
      let c = Char.code s.[i] in
      if c < 0x80 then loop (i + 1) (c :: acc)
      else if c land 0xE0 = 0xC0 && i + 1 < n then
        let cp =
          ((c land 0x1F) lsl 6) lor (Char.code s.[i + 1] land 0x3F)
        in
        loop (i + 2) (cp :: acc)
      else if c land 0xF0 = 0xE0 && i + 2 < n then
        let cp =
          ((c land 0x0F) lsl 12)
          lor ((Char.code s.[i + 1] land 0x3F) lsl 6)
          lor (Char.code s.[i + 2] land 0x3F)
        in
        loop (i + 3) (cp :: acc)
      else if c land 0xF8 = 0xF0 && i + 3 < n then
        let cp =
          ((c land 0x07) lsl 18)
          lor ((Char.code s.[i + 1] land 0x3F) lsl 12)
          lor ((Char.code s.[i + 2] land 0x3F) lsl 6)
          lor (Char.code s.[i + 3] land 0x3F)
        in
        loop (i + 4) (cp :: acc)
      else loop (i + 1) (0xFFFD :: acc)
  in
  loop 0 []

let rtl_utf8_encode (cps : int list) : string =
  let buf = Buffer.create (List.length cps * 2) in
  List.iter (fun cp ->
    if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
    else if cp < 0x800 then begin
      Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
    end else if cp < 0x10000 then begin
      Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
    end else begin
      Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
    end
  ) cps;
  Buffer.contents buf

let rtl_is_rtl_cp (cp : int) : bool =
  (cp >= 0x0590 && cp <= 0x05FF)
  || (cp >= 0x0600 && cp <= 0x06FF)
  || (cp >= 0x0750 && cp <= 0x077F)
  || (cp >= 0x08A0 && cp <= 0x08FF)
  || (cp >= 0xFB1D && cp <= 0xFDFF)
  || (cp >= 0xFE70 && cp <= 0xFEFF)

let rtl_is_combining (cp : int) : bool =
  (cp >= 0x0300 && cp <= 0x036F)
  || (cp >= 0x0591 && cp <= 0x05BD)
  || cp = 0x05BF
  || (cp >= 0x05C1 && cp <= 0x05C2)
  || (cp >= 0x05C4 && cp <= 0x05C5)
  || cp = 0x05C7
  || (cp >= 0x0610 && cp <= 0x061A)
  || (cp >= 0x064B && cp <= 0x065F)
  || cp = 0x0670
  || (cp >= 0x06D6 && cp <= 0x06ED)
  || (cp >= 0x08D3 && cp <= 0x08FF)
  || (cp >= 0xFE00 && cp <= 0xFE0F)

let rtl_is_neutral (cp : int) : bool =
  cp = 0x20
  || (cp >= 0x09 && cp <= 0x0D)
  || (cp >= 0x21 && cp <= 0x2F)
  || (cp >= 0x3A && cp <= 0x40)
  || (cp >= 0x5B && cp <= 0x60)
  || (cp >= 0x7B && cp <= 0x7E)
  || cp = 0x00A0 || cp = 0x00AB || cp = 0x00BB
  || (cp >= 0x2010 && cp <= 0x2027)
  || (cp >= 0x2030 && cp <= 0x205E)
  || cp = 0x060C || cp = 0x061B || cp = 0x061F
  || cp = 0x066A || cp = 0x066D
  || cp = 0x200C || cp = 0x200D

(* (码点, 能否向前连接, 能否向后连接, (独立, 词尾, 词首, 词中)) *)
let rtl_arabic_table : (int * bool * bool * (int * int * int * int)) list = [
  (0x0621, false, false, (0xFE80, 0xFE80, 0xFE80, 0xFE80));
  (0x0622, true, false, (0xFE81, 0xFE82, 0xFE81, 0xFE82));
  (0x0623, true, false, (0xFE83, 0xFE84, 0xFE83, 0xFE84));
  (0x0624, true, false, (0xFE85, 0xFE86, 0xFE85, 0xFE86));
  (0x0625, true, false, (0xFE87, 0xFE88, 0xFE87, 0xFE88));
  (0x0626, true, true, (0xFE89, 0xFE8A, 0xFE8B, 0xFE8C));
  (0x0627, true, false, (0xFE8D, 0xFE8E, 0xFE8D, 0xFE8E));
  (0x0628, true, true, (0xFE8F, 0xFE90, 0xFE91, 0xFE92));
  (0x0629, true, false, (0xFE93, 0xFE94, 0xFE93, 0xFE94));
  (0x062A, true, true, (0xFE95, 0xFE96, 0xFE97, 0xFE98));
  (0x062B, true, true, (0xFE99, 0xFE9A, 0xFE9B, 0xFE9C));
  (0x062C, true, true, (0xFE9D, 0xFE9E, 0xFE9F, 0xFEA0));
  (0x062D, true, true, (0xFEA1, 0xFEA2, 0xFEA3, 0xFEA4));
  (0x062E, true, true, (0xFEA5, 0xFEA6, 0xFEA7, 0xFEA8));
  (0x062F, true, false, (0xFEA9, 0xFEAA, 0xFEA9, 0xFEAA));
  (0x0630, true, false, (0xFEAB, 0xFEAC, 0xFEAB, 0xFEAC));
  (0x0631, true, false, (0xFEAD, 0xFEAE, 0xFEAD, 0xFEAE));
  (0x0632, true, false, (0xFEAF, 0xFEB0, 0xFEAF, 0xFEB0));
  (0x0633, true, true, (0xFEB1, 0xFEB2, 0xFEB3, 0xFEB4));
  (0x0634, true, true, (0xFEB5, 0xFEB6, 0xFEB7, 0xFEB8));
  (0x0635, true, true, (0xFEB9, 0xFEBA, 0xFEBB, 0xFEBC));
  (0x0636, true, true, (0xFEBD, 0xFEBE, 0xFEBF, 0xFEC0));
  (0x0637, true, true, (0xFEC1, 0xFEC2, 0xFEC3, 0xFEC4));
  (0x0638, true, true, (0xFEC5, 0xFEC6, 0xFEC7, 0xFEC8));
  (0x0639, true, true, (0xFEC9, 0xFECA, 0xFECB, 0xFECC));
  (0x063A, true, true, (0xFECD, 0xFECE, 0xFECF, 0xFED0));
  (0x0641, true, true, (0xFED1, 0xFED2, 0xFED3, 0xFED4));
  (0x0642, true, true, (0xFED5, 0xFED6, 0xFED7, 0xFED8));
  (0x0643, true, true, (0xFED9, 0xFEDA, 0xFEDB, 0xFEDC));
  (0x0644, true, true, (0xFEDD, 0xFEDE, 0xFEDF, 0xFEE0));
  (0x0645, true, true, (0xFEE1, 0xFEE2, 0xFEE3, 0xFEE4));
  (0x0646, true, true, (0xFEE5, 0xFEE6, 0xFEE7, 0xFEE8));
  (0x0647, true, true, (0xFEE9, 0xFEEA, 0xFEEB, 0xFEEC));
  (0x0648, true, false, (0xFEED, 0xFEEE, 0xFEED, 0xFEEE));
  (0x0649, true, false, (0xFEEF, 0xFEF0, 0xFEEF, 0xFEF0));
  (0x064A, true, true, (0xFEF1, 0xFEF2, 0xFEF3, 0xFEF4));
  (0x067E, true, true, (0xFB56, 0xFB57, 0xFB58, 0xFB59));
  (0x0686, true, true, (0xFB7A, 0xFB7B, 0xFB7C, 0xFB7D));
  (0x0698, true, false, (0xFB8A, 0xFB8B, 0xFB8A, 0xFB8B));
  (0x06A9, true, true, (0xFB8E, 0xFB8F, 0xFB90, 0xFB91));
  (0x06AF, true, true, (0xFB92, 0xFB93, 0xFB94, 0xFB95));
  (0x06CC, true, true, (0xFBFC, 0xFBFD, 0xFBFE, 0xFBFF));
]

let rtl_arabic_info (cp : int) =
  List.find_opt (fun (c, _, _, _) -> c = cp) rtl_arabic_table

let rtl_tokenize (cps : int list) : (bool * int list) list =
  let tokens = ref [] in
  let cur_kind : bool option ref = ref None in
  let cur_chars = ref [] in
  let pending = ref [] in
  let flush () =
    match !cur_kind with
    | Some k ->
        let chars = List.rev !pending @ List.rev !cur_chars in
        tokens := (k, chars) :: !tokens;
        cur_kind := None;
        cur_chars := [];
        pending := []
    | None -> ()
  in
  List.iter (fun cp ->
    if rtl_is_combining cp || rtl_is_neutral cp then begin
      if !cur_kind = None then pending := cp :: !pending
      else cur_chars := cp :: !cur_chars
    end else begin
      let is_rtl = rtl_is_rtl_cp cp in
      match !cur_kind with
      | Some k when k = is_rtl -> cur_chars := cp :: !cur_chars
      | _ ->
          flush ();
          cur_kind := Some is_rtl;
          cur_chars := cp :: !pending;
          pending := []
    end
  ) cps;
  flush ();
  let result = List.rev !tokens in
  let trailing = List.rev !pending in
  if trailing = [] then result
  else match List.rev result with
    | last :: rest_rev -> List.rev ((fst last, snd last @ trailing) :: rest_rev)
    | [] -> [ (false, trailing) ]

let rtl_to_items (cps : int list) : (int * int list) list =
  List.fold_left (fun acc cp ->
    if rtl_is_combining cp then
      match acc with
      | (base, marks) :: rest -> (base, marks @ [cp]) :: rest
      | [] -> [ (cp, []) ]
    else (cp, []) :: acc
  ) [] cps
  |> List.rev

let rtl_shape_items (items : (int * int list) list) : (int * int list) list =
  let arr = Array.of_list items in
  let n = Array.length arr in
  let info i = rtl_arabic_info (fst arr.(i)) in
  let joins_prev i =
    match info i with Some (_, jp, _, _) -> jp | None -> false
  in
  let joins_next i =
    match info i with Some (_, _, jn, _) -> jn | None -> false
  in
  Array.init n (fun i ->
    let (cp, marks) = arr.(i) in
    match info i with
    | None -> (cp, marks)
    | Some (_, jp, jn, (iso, fin, ini, med)) ->
        let conn_prev = i > 0 && joins_next (i - 1) && jp in
        let conn_next = i < n - 1 && jn && joins_prev (i + 1) in
        let form =
          match conn_prev, conn_next with
          | true, true -> med
          | true, false -> fin
          | false, true -> ini
          | false, false -> iso
        in
        (form, marks)
  )
  |> Array.to_list

let rtl_contains_rtl (cps : int list) : bool =
  List.exists rtl_is_rtl_cp cps

let rtl_first_strong_rtl (cps : int list) : bool =
  let rec loop = function
    | [] -> false
    | cp :: rest ->
        if rtl_is_combining cp || rtl_is_neutral cp then loop rest
        else if cp >= 0x30 && cp <= 0x39 then loop rest
        else if rtl_is_rtl_cp cp then true
        else false
  in
  loop cps

let rtl_visualize ~(base_rtl : bool) (s : string) : string =
  let cps = rtl_utf8_decode s in
  if not (rtl_contains_rtl cps) then s
  else begin
    let tokens = rtl_tokenize cps in
    let tokens = if base_rtl then List.rev tokens else tokens in
    let out =
      List.concat_map (fun (is_rtl, chars) ->
        if not is_rtl then chars
        else begin
          let items = rtl_to_items chars in
          let items = rtl_shape_items items in
          List.rev items
          |> List.concat_map (fun (base, marks) -> base :: marks)
        end
      ) tokens
    in
    rtl_utf8_encode out
  end

let has_rtl_text (s : string) : bool =
  rtl_contains_rtl (rtl_utf8_decode s)

(** Visualize mixed text and also return a mapping from each logical byte
    offset in the source string to a visual byte offset in the rendered string. *)
let rtl_visualize_with_map ~(base_rtl : bool) (s : string)
    : string * int array =
  let n = String.length s in
  let cps = rtl_utf8_decode s in
  if not (rtl_contains_rtl cps) then
    (s, Array.init (n + 1) (fun i -> i))
  else begin
    let cp_arr = Array.of_list cps in
    let count = Array.length cp_arr in
    let offsets = Array.make (count + 1) n in
    let pos = ref 0 in
    for i = 0 to count - 1 do
      offsets.(i) <- !pos;
      let cp = cp_arr.(i) in
      let len =
        if cp < 0x80 then 1
        else if cp < 0x800 then 2
        else if cp < 0x10000 then 3
        else 4
      in
      pos := min n (!pos + len)
    done;
    offsets.(count) <- n;
    let tokens = rtl_tokenize cps in
    let cursor = ref 0 in
    let token_pairs =
      List.map (fun (is_rtl, chars) ->
        let pairs =
          List.map (fun cp ->
            let i = !cursor in
            incr cursor;
            (cp, i)) chars
        in
        (is_rtl, pairs)
      ) tokens
    in
    let token_groups =
      List.map (fun (is_rtl, pairs) ->
        if not is_rtl then
          List.map (fun (cp, i) ->
            let str = rtl_utf8_encode [ cp ] in
            (str, offsets.(i), offsets.(i + 1), false)) pairs
        else begin
          let items =
            List.fold_left (fun acc (cp, i) ->
              if rtl_is_combining cp then
                match acc with
                | (b, bi, marks) :: rest ->
                    (b, bi, marks @ [ (cp, i) ]) :: rest
                | [] -> [ (cp, i, []) ]
              else (cp, i, []) :: acc
            ) [] pairs
            |> List.rev
          in
          let arr = Array.of_list items in
          let m = Array.length arr in
          let info idx =
            match arr.(idx) with
            | (cp, _, _) -> rtl_arabic_info cp
          in
          let joins_prev idx =
            match info idx with Some (_, jp, _, _) -> jp | None -> false
          in
          let joins_next idx =
            match info idx with Some (_, _, jn, _) -> jn | None -> false
          in
          let shaped =
            Array.init m (fun idx ->
              let (cp, bi, marks) = arr.(idx) in
              match info idx with
              | None -> (cp, bi, marks)
              | Some (_, jp, jn, (iso, fin, ini, med)) ->
                  let conn_prev = idx > 0 && joins_next (idx - 1) && jp in
                  let conn_next =
                    idx < m - 1 && jn && joins_prev (idx + 1)
                  in
                  let form =
                    match conn_prev, conn_next with
                    | true, true -> med
                    | true, false -> fin
                    | false, true -> ini
                    | false, false -> iso
                  in
                  (form, bi, marks))
          in
          Array.to_list shaped
          |> List.rev
          |> List.map (fun (base_cp, bi, marks) ->
               let str = rtl_utf8_encode (base_cp :: List.map fst marks) in
               let idxs = bi :: List.map snd marks in
               let lo = List.fold_left min bi idxs in
               let hi = List.fold_left max bi idxs in
               (str, offsets.(lo), offsets.(hi + 1), true))
        end
      ) token_pairs
    in
    let token_groups =
      if base_rtl then List.rev token_groups else token_groups
    in
    let groups = List.concat token_groups in
    let buf = Buffer.create (n * 2) in
    let map = Array.make (n + 1) (-1) in
    List.iter (fun (str, ls, le, rev) ->
      let vs = Buffer.length buf in
      Buffer.add_string buf str;
      let ve = Buffer.length buf in
      let set idx v =
        if idx >= 0 && idx <= n then map.(idx) <- v
      in
      if rev then begin set ls ve; set le vs end
      else begin set ls vs; set le ve end
    ) groups;
    let last = ref 0 in
    for i = 0 to n do
      if map.(i) >= 0 then last := map.(i) else map.(i) <- !last
    done;
    (Buffer.contents buf, map)
  end

(** 按当前界面语言方向把混合文本转换为可直接 LTR 渲染的视觉顺序 *)
let display_current (s : string) : string =
  let cps = rtl_utf8_decode s in
  if not (rtl_contains_rtl cps) then s
  else rtl_visualize ~base_rtl:(is_rtl_lang !current_lang) s

(** 自动根据首个强字符方向排版（用于语言名称等独立文本） *)
let display_text (s : string) : string =
  let cps = rtl_utf8_decode s in
  if not (rtl_contains_rtl cps) then s
  else rtl_visualize ~base_rtl:(rtl_first_strong_rtl cps) s

(** 统计字符串中的 printf 占位符数量（%% 不计） *)
let rtl_format_spec_count (s : string) : int =
  let n = String.length s in
  let rec loop i count =
    if i >= n then count
    else if s.[i] = '%' then
      if i + 1 < n && s.[i + 1] = '%' then loop (i + 2) count
      else if i + 1 < n
              && (match s.[i + 1] with
                  | 'd' | 's' | 'i' | 'f' | 'x' | 'X' | 'u' | 'c' | 'g' -> true
                  | _ -> false)
      then loop (i + 2) (count + 1)
      else loop (i + 1) count
    else loop (i + 1) count
  in
  loop 0 0

(** 从 JSON 对象加载键值对到指定表中 *)
let _load_json_obj (table : (string, string) Hashtbl.t) (json : Yojson.Basic.t) =
  match json with
  | `Assoc pairs ->
      List.iter (fun (key, value) ->
        match value with
        | `String s -> Hashtbl.replace table key s
        | _ -> ()
      ) pairs
  | _ -> ()

(** 从目录加载所有 JSON 翻译文件；文件名（去掉 .json）即语言代码。
    兼容旧版 zh.json：其代码会规范化为 zh-CN。 *)
let load_from_dir (dir : string) =
  Hashtbl.clear tables;
  Hashtbl.clear en_table;
  (try
     let files = Sys.readdir dir in
     Array.sort String.compare files;
     let has_zh_cn =
       Sys.file_exists (Filename.concat dir "zh-CN.json")
     in
     Array.iter (fun f ->
       if Filename.check_suffix f ".json" then begin
         let raw_code = Filename.chop_suffix f ".json" in
         (* 同时存在新版 zh-CN.json 与旧版 zh.json 时忽略旧文件，避免覆盖新翻译 *)
         if not (raw_code = "zh" && has_zh_cn) then begin
           let code = normalize_lang_code raw_code in
           let table = if code = "en" then en_table else Hashtbl.create 256 in
           let path = Filename.concat dir f in
           try
             let json = Yojson.Basic.from_file path in
             _load_json_obj table json;
             if code <> "en" then Hashtbl.replace tables code table
           with exn ->
             Printf.eprintf "[Locale] Warning: cannot load %s: %s\n%!"
               path (Printexc.to_string exn)
         end
       end
     ) files
   with exn ->
     Printf.eprintf "[Locale] Warning: cannot read %s: %s\n%!"
       dir (Printexc.to_string exn));
  Hashtbl.replace tables "en" en_table;
  (* 兼容仅提供 zh.json 的旧数据目录 *)
  if not (Hashtbl.mem tables "zh-CN") then
    (match Hashtbl.find_opt tables "zh" with
     | Some t -> Hashtbl.replace tables "zh-CN" t
     | None -> ())

(** 简单键查找：当前语言表 → 英文表 → key；
    RTL 界面语言下返回已完成预塑形/重排的可视顺序文本
    （含多个 printf 占位符的模板原样返回，由调用方格式化后再调用 display_current）。 *)
let tr (key : string) : string =
  let table =
    match Hashtbl.find_opt tables !current_lang with
    | Some t -> t
    | None -> en_table
  in
  let raw =
    match Hashtbl.find_opt table key with
    | Some s -> s
    | None ->
        (match Hashtbl.find_opt en_table key with
         | Some s -> s
         | None -> key)
  in
  if is_rtl_lang !current_lang then
    if rtl_format_spec_count raw > 1 then raw
    else display_current raw
  else raw

(** Check whether a key exists in the current or English table *)
let has_key (key : string) : bool =
  let table =
    match Hashtbl.find_opt tables !current_lang with
    | Some t -> t
    | None -> en_table
  in
  Hashtbl.mem table key || Hashtbl.mem en_table key
