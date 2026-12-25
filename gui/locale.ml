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

(** 简单键查找：当前语言表 → 英文表 → key *)
let tr (key : string) : string =
  let table =
    match Hashtbl.find_opt tables !current_lang with
    | Some t -> t
    | None -> en_table
  in
  match Hashtbl.find_opt table key with
  | Some s -> s
  | None ->
      (match Hashtbl.find_opt en_table key with
       | Some s -> s
       | None -> key)
