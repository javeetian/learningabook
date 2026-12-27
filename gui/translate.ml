(** 在线翻译服务客户端。

    支持三种翻译服务：
    - Google Translate 公开网页接口（无需 API key，需要网络连接）
    - DeepL API（需要 API key；以 :fx 结尾的 Free key 自动使用 api-free 端点）
    - OpenAI 兼容的 Chat Completions 接口（自定义 Base URL、模型与 API key，
      可用于 OpenAI / DeepSeek / 本地 Ollama 等兼容服务） *)

external system_locale_name : unit -> string = "caml_system_language"

let http_post url content_type headers body timeout_ms =
  Http_client.post_raw ~url ~content_type ~headers ~body ~timeout_ms

type provider_config = {
  provider : string;  (* "google" | "deepl" | "openai" *)
  api_key : string;
  base_url : string;
  model : string;
}

type translation = {
  source_text : string;
  translated_text : string;
  detected_lang : string;
  target_lang : string;
  provider : string;
  truncated : bool;
}

let default_config = {
  provider = "google";
  api_key = "";
  base_url = "https://api.openai.com/v1";
  model = "gpt-4o-mini";
}

let normalize_provider (p : string) : string =
  match String.lowercase_ascii (String.trim p) with
  | "deepl" | "deep-l" -> "deepl"
  | "openai" | "openai-compatible" | "openai_compatible"
  | "openai 兼容" | "openai-compatible-api" -> "openai"
  | _ -> "google"

let is_supported_provider p =
  let p = String.lowercase_ascii (String.trim p) in
  p = "google" || p = "deepl" || p = "openai"

let normalize_config (c : provider_config) : provider_config =
  { provider = normalize_provider c.provider;
    api_key = String.trim c.api_key;
    base_url = String.trim c.base_url;
    model = String.trim c.model }

(** 返回配置错误（英文，用于 Translate 内部）；主线程会另外给出本地化提示 *)
let config_error (c : provider_config) : string option =
  let c = normalize_config c in
  match c.provider with
  | "deepl" ->
      if c.api_key = "" then Some "DeepL API key is not configured" else None
  | "openai" ->
      if c.api_key = "" then Some "OpenAI API key is not configured"
      else if c.base_url = "" then Some "OpenAI-compatible base URL is not configured"
      else if not (String.length c.base_url >= 7
                   && (String.sub c.base_url 0 7 = "http://"
                       || (String.length c.base_url >= 8
                           && String.sub c.base_url 0 8 = "https://")))
      then Some "OpenAI-compatible base URL must start with http:// or https://"
      else if c.model = "" then Some "OpenAI-compatible model is not configured"
      else None
  | _ -> None

let provider_display_name (c : provider_config) : string =
  let c = normalize_config c in
  match c.provider with
  | "deepl" -> "DeepL"
  | "openai" ->
      if c.model <> "" then "OpenAI-compatible (" ^ c.model ^ ")"
      else "OpenAI-compatible"
  | _ -> "Google Translate"

let max_chars = 3000

(** 目标语言注册表：代码、中英文显示名、OpenAI 提示语言名、DeepL 目标语言代码。
    auto 表示根据界面语言自动在中/英之间互译；也允许用户输入自定义语言代码。 *)
type language_option = {
  lo_code : string;
  lo_zh : string;
  lo_en : string;
  lo_openai : string;
  lo_deepl : string option;
}

let make_language code zh en openai deepl =
  { lo_code = code; lo_zh = zh; lo_en = en; lo_openai = openai;
    lo_deepl = deepl }

let language_registry : language_option list = [
  make_language "zh-CN" "简体中文" "Chinese (Simplified)" "Simplified Chinese" (Some "ZH-HANS");
  make_language "zh-TW" "繁體中文" "Chinese (Traditional)" "Traditional Chinese" (Some "ZH-HANT");
  make_language "en" "英语" "English" "English" (Some "EN-US");
  make_language "ja" "日语" "Japanese" "Japanese" (Some "JA");
  make_language "ko" "韩语" "Korean" "Korean" (Some "KO");
  make_language "fr" "法语" "French" "French" (Some "FR");
  make_language "de" "德语" "German" "German" (Some "DE");
  make_language "es" "西班牙语" "Spanish" "Spanish" (Some "ES");
  make_language "ru" "俄语" "Russian" "Russian" (Some "RU");
  make_language "ar" "阿拉伯语" "Arabic" "Arabic" (Some "AR");
  make_language "pt" "葡萄牙语" "Portuguese" "Portuguese" (Some "PT-BR");
  make_language "it" "意大利语" "Italian" "Italian" (Some "IT");
  make_language "nl" "荷兰语" "Dutch" "Dutch" (Some "NL");
  make_language "pl" "波兰语" "Polish" "Polish" (Some "PL");
  make_language "tr" "土耳其语" "Turkish" "Turkish" (Some "TR");
  make_language "uk" "乌克兰语" "Ukrainian" "Ukrainian" (Some "UK");
  make_language "vi" "越南语" "Vietnamese" "Vietnamese" None;
  make_language "th" "泰语" "Thai" "Thai" None;
  make_language "id" "印度尼西亚语" "Indonesian" "Indonesian" (Some "ID");
  make_language "ms" "马来语" "Malay" "Malay" None;
  make_language "hi" "印地语" "Hindi" "Hindi" None;
  make_language "bn" "孟加拉语" "Bengali" "Bengali" None;
  make_language "fa" "波斯语" "Persian" "Persian" None;
  make_language "he" "希伯来语" "Hebrew" "Hebrew" None;
  make_language "el" "希腊语" "Greek" "Greek" (Some "EL");
  make_language "sv" "瑞典语" "Swedish" "Swedish" (Some "SV");
  make_language "no" "挪威语" "Norwegian" "Norwegian" (Some "NB");
  make_language "da" "丹麦语" "Danish" "Danish" (Some "DA");
  make_language "fi" "芬兰语" "Finnish" "Finnish" (Some "FI");
  make_language "cs" "捷克语" "Czech" "Czech" (Some "CS");
  make_language "hu" "匈牙利语" "Hungarian" "Hungarian" (Some "HU");
  make_language "ro" "罗马尼亚语" "Romanian" "Romanian" (Some "RO");
  make_language "bg" "保加利亚语" "Bulgarian" "Bulgarian" (Some "BG");
  make_language "sk" "斯洛伐克语" "Slovak" "Slovak" (Some "SK");
  make_language "sl" "斯洛文尼亚语" "Slovenian" "Slovenian" (Some "SL");
  make_language "hr" "克罗地亚语" "Croatian" "Croatian" None;
  make_language "sr" "塞尔维亚语" "Serbian" "Serbian" None;
  make_language "lt" "立陶宛语" "Lithuanian" "Lithuanian" (Some "LT");
  make_language "lv" "拉脱维亚语" "Latvian" "Latvian" (Some "LV");
  make_language "et" "爱沙尼亚语" "Estonian" "Estonian" (Some "ET");
  make_language "ca" "加泰罗尼亚语" "Catalan" "Catalan" None;
  make_language "sw" "斯瓦希里语" "Swahili" "Swahili" None;
  make_language "af" "南非荷兰语" "Afrikaans" "Afrikaans" None;
  make_language "sq" "阿尔巴尼亚语" "Albanian" "Albanian" None;
  make_language "mk" "马其顿语" "Macedonian" "Macedonian" None;
  make_language "is" "冰岛语" "Icelandic" "Icelandic" None;
  make_language "ga" "爱尔兰语" "Irish" "Irish" None;
  make_language "cy" "威尔士语" "Welsh" "Welsh" None;
]

let find_code_ci (code : string) : language_option option =
  let low = String.lowercase_ascii (String.trim code) in
  List.find_opt (fun l -> String.lowercase_ascii l.lo_code = low)
    language_registry

(** 查找已知语言；兼容检测/接口返回的别名（zh、zh-hans、iw、en-US 等） *)
let find_language (raw : string) : language_option option =
  let low = String.lowercase_ascii (String.trim raw) in
  let low =
    String.map (fun c -> if c = '_' then '-' else c) low
  in
  match low with
  | "" -> None
  | "zh" | "zh-cn" | "zh-hans" | "zh-sg" -> find_code_ci "zh-CN"
  | "zh-tw" | "zh-hant" | "zh-hk" | "zh-mo" -> find_code_ci "zh-TW"
  | "en-us" | "en-gb" | "en-au" | "en-ca" | "en-in" -> find_code_ci "en"
  | "pt-br" | "pt-pt" -> find_code_ci "pt"
  | "iw" -> find_code_ci "he"
  | "nb" | "nn" -> find_code_ci "no"
  | _ ->
      (match find_code_ci low with
       | Some _ as found -> found
       | None ->
           (match String.index_opt low '-' with
            | Some i ->
                let base = String.sub low 0 i in
                if base = "nb" || base = "nn" then find_code_ci "no"
                else find_code_ci base
            | None -> None))

let is_valid_custom_target_code (code : string) : bool =
  let s = String.trim code in
  let n = String.length s in
  if n < 2 || n > 16 then false
  else begin
    let ok = ref true in
    String.iteri (fun i c ->
      let is_alpha = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') in
      let is_digit = c >= '0' && c <= '9' in
      if i = 0 then begin
        if not is_alpha then ok := false
      end else if not (is_alpha || is_digit || c = '-' || c = '_') then
        ok := false
    ) s;
    !ok
  end

(** 规范化目标语言输入：auto / 已知语言别名 / 合法的自定义语言代码 *)
let normalize_target_code_input (raw : string) : string option =
  let s = String.trim raw in
  if String.lowercase_ascii s = "auto" then Some "auto"
  else
    match find_language s with
    | Some l -> Some l.lo_code
    | None -> if is_valid_custom_target_code s then Some s else None

let supported_targets =
  "auto" :: List.map (fun l -> l.lo_code) language_registry

let is_supported_target code =
  let s = String.trim code in
  String.lowercase_ascii s = "auto"
  || find_language s <> None
  || is_valid_custom_target_code s

let language_label (raw : string) : string =
  let s = String.trim raw in
  if s = "" then Locale.tr "translate.lang_auto"
  else if String.lowercase_ascii s = "auto" then
    Locale.tr "translate.target_auto"
  else
    match find_language s with
    | Some l ->
        (match Locale.get_lang () with
         | "zh-CN" -> l.lo_zh
         | "en" -> l.lo_en
         | _ -> Locale.display_text (Locale.native_language_name l.lo_code))
    | None -> String.uppercase_ascii s

let truncate_chars ~max_chars (s : string) : string * bool =
  let n = String.length s in
  if max_chars <= 0 then ("", n > 0)
  else begin
    let i = ref 0 in
    let count = ref 0 in
    while !i < n && !count < max_chars do
      let dec = String.get_utf_8_uchar s !i in
      let len = max 1 (Uchar.utf_decode_length dec) in
      i := !i + len;
      incr count
    done;
    if !i >= n then (s, false)
    else (String.sub s 0 !i, true)
  end

let url_encode (s : string) : string =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c ->
    match c with
    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' ->
        Buffer.add_char buf c
    | _ ->
        Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c))
  ) s;
  Buffer.contents buf

let primary_lang (code : string) : string =
  let lower = String.lowercase_ascii (String.trim code) in
  match String.index_opt lower '-' with
  | Some i -> String.sub lower 0 i
  | None ->
      (match String.index_opt lower '_' with
       | Some i -> String.sub lower 0 i
       | None -> lower)

(** 自动目标语言：优先跟随系统区域语言（Windows 用户默认区域设置 / LANG），
    系统语言不在支持列表时回退到应用界面语言 *)
let system_target_lang () : string option =
  let raw = try String.trim (system_locale_name ()) with _ -> "" in
  let raw =
    if raw <> "" then raw
    else
      let env =
        match Sys.getenv_opt "LC_ALL" with
        | Some v when String.trim v <> "" -> v
        | _ ->
            (match Sys.getenv_opt "LANG" with
             | Some v -> v
             | None -> "")
      in
      String.trim env
  in
  let raw =
    match String.index_opt raw '.' with
    | Some i -> String.sub raw 0 i
    | None -> raw
  in
  match find_language raw with
  | Some l -> Some l.lo_code
  | None -> None

let locale_target_lang () : string =
  match find_language (Locale.get_lang ()) with
  | Some l -> l.lo_code
  | None -> "en"

let ui_target_lang () : string =
  match system_target_lang () with
  | Some code -> code
  | None -> locale_target_lang ()

(** auto 模式下检测到的源语言与目标语言相同时改译的另一语言 *)
let alternate_target_lang (target : string) : string =
  let tgt = primary_lang target in
  if tgt = "zh" then "en"
  else if tgt = "en" then "zh-CN"
  else "en"

let shorter (s : string) (max_len : int) : string =
  let s = String.trim s in
  if String.length s <= max_len then s
  else String.sub s 0 max_len ^ "..."

(** 从错误响应中尽量提取服务端给出的可读错误信息 *)
let response_error (status : int) (body : string) : string =
  let body = String.trim body in
  let server_msg =
    try
      match Yojson.Basic.from_string body with
      | `Assoc fields ->
          (match List.assoc_opt "error" fields with
           | Some (`Assoc ef) ->
               (match List.assoc_opt "message" ef with
                | Some (`String m) -> Some m
                | _ -> None)
           | Some (`String m) -> Some m
           | _ ->
               (match List.assoc_opt "message" fields with
                | Some (`String m) -> Some m
                | _ -> None))
      | _ -> None
    with _ -> None
  in
  match server_msg with
  | Some m when String.trim m <> "" -> String.trim m
  | _ ->
      if status = 0 then (if body = "" then "network error" else body)
      else if status <> 200 then
        (if body = "" then Printf.sprintf "HTTP %d" status
         else Printf.sprintf "HTTP %d: %s" status (shorter body 240))
      else body

let post_json ~(url : string) ~(headers : string) ~(body : string)
    ~(timeout_ms : int) : (string, string) result =
  let status, response =
    http_post url "application/json; charset=utf-8" headers body timeout_ms
  in
  if status = 200 then Ok response else Error (response_error status response)

(* ── Google Translate ── *)

let google_endpoint = "https://translate.googleapis.com/translate_a/single"

let google_request ~(text : string) ~(target : string) :
    (string * string, string) result =
  let body =
    Printf.sprintf "client=gtx&sl=auto&tl=%s&dt=t&q=%s"
      (url_encode target) (url_encode text)
  in
  let status, response =
    http_post google_endpoint "application/x-www-form-urlencoded; charset=utf-8"
      "" body 15000
  in
  if status = 0 then
    Error
      (let msg = String.trim response in
       if msg = "" then "network error" else msg)
  else if status <> 200 then
    Error (response_error status response)
  else
    try
      let json = Yojson.Basic.from_string response in
      match json with
      | `List (segments :: _rest) ->
          let buf = Buffer.create 256 in
          (match segments with
           | `List items ->
               List.iter (function
                 | `List (first :: _) ->
                     (match first with
                      | `String s -> Buffer.add_string buf s
                      | _ -> ())
                 | _ -> ()) items
           | _ -> ());
          let translated = String.trim (Buffer.contents buf) in
          let detected =
            match json with
            | `List (_ :: _ :: `String lang :: _) -> lang
            | _ -> ""
          in
          if translated = "" then Error "empty translation response"
          else Ok (translated, detected)
      | _ -> Error "invalid translation response"
    with exn -> Error ("invalid translation response: " ^ Printexc.to_string exn)

(* ── DeepL ── *)

let deepl_target_lang (code : string) : string option =
  match find_language code with
  | Some l -> l.lo_deepl
  | None ->
      let s = String.trim code in
      if s = "" || String.lowercase_ascii s = "auto" then None
      else Some (String.uppercase_ascii s)

let deepl_endpoint_for_key (key : string) : string =
  let n = String.length key in
  let is_free =
    n >= 3 && String.sub key (n - 3) 3 = ":fx"
  in
  if is_free then "https://api-free.deepl.com/v2/translate"
  else "https://api.deepl.com/v2/translate"

let deepl_request ~(config : provider_config) ~(text : string)
    ~(target : string) : (string * string, string) result =
  let cfg = normalize_config config in
  if cfg.api_key = "" then Error "DeepL API key is not configured"
  else begin
    match deepl_target_lang target with
    | None -> Error "DeepL does not support the selected target language"
    | Some target_code ->
    let endpoint = deepl_endpoint_for_key cfg.api_key in
    let headers = "Authorization: DeepL-Auth-Key " ^ cfg.api_key in
    let body =
      Yojson.Basic.to_string
        (`Assoc [
           ("text", `List [ `String text ]);
           ("target_lang", `String target_code);
           ("preserve_formatting", `Bool true);
         ])
    in
    match post_json ~url:endpoint ~headers ~body ~timeout_ms:30000 with
    | Error _ as err -> err
    | Ok response ->
        (try
           let json = Yojson.Basic.from_string response in
           match json with
           | `Assoc fields ->
               (match List.assoc_opt "translations" fields with
                | Some (`List (first :: _)) ->
                    let translated =
                      match first with
                      | `Assoc tf ->
                          (match List.assoc_opt "text" tf with
                           | Some (`String s) -> String.trim s
                           | _ -> "")
                      | _ -> ""
                    in
                    let detected =
                      match first with
                      | `Assoc tf ->
                          (match List.assoc_opt "detected_source_language" tf with
                           | Some (`String s) -> s
                           | _ -> "")
                      | _ -> ""
                    in
                    if translated = "" then
                      Error "empty translation response"
                    else Ok (translated, detected)
                | _ -> Error "invalid translation response")
           | _ -> Error "invalid translation response"
         with exn ->
           Error ("invalid translation response: " ^ Printexc.to_string exn))
  end

(* ── OpenAI-compatible Chat Completions ── *)

let openai_language_name (code : string) : string =
  match find_language code with
  | Some l -> l.lo_openai
  | None ->
      let s = String.trim code in
      if String.lowercase_ascii s = "auto" then "" else s

let openai_endpoint (base_url : string) : string =
  let base = String.trim base_url in
  let rec strip_trailing s =
    let n = String.length s in
    if n > 0 && s.[n - 1] = '/' then strip_trailing (String.sub s 0 (n - 1))
    else s
  in
  let base = strip_trailing base in
  let suffix = "/chat/completions" in
  let sl = String.length suffix in
  if String.length base >= sl
     && String.sub base (String.length base - sl) sl = suffix
  then base
  else base ^ suffix

(** 粗略判断文本是否以中文/日文/韩文/俄文为主（用于 OpenAI 兼容接口的自动模式） *)
let guess_lang (text : string) : string =
  let n = String.length text in
  let i = ref 0 in
  let has_kana = ref false in
  let has_hangul = ref false in
  let has_cjk = ref false in
  let has_cyrillic = ref false in
  let steps = ref 0 in
  while !i < n && !steps < 4000 do
    let dec = String.get_utf_8_uchar text !i in
    let len = max 1 (Uchar.utf_decode_length dec) in
    if Uchar.utf_decode_is_valid dec then begin
      let cp = Uchar.to_int (Uchar.utf_decode_uchar dec) in
      if (cp >= 0x3040 && cp <= 0x30FF) || (cp >= 0x31F0 && cp <= 0x31FF) then
        has_kana := true
      else if cp >= 0xAC00 && cp <= 0xD7AF then has_hangul := true
      else if (cp >= 0x4E00 && cp <= 0x9FFF) || (cp >= 0x3400 && cp <= 0x4DBF) then
        has_cjk := true
      else if cp >= 0x0400 && cp <= 0x04FF then has_cyrillic := true
    end;
    i := !i + len;
    incr steps
  done;
  if !has_hangul then "ko"
  else if !has_kana then "ja"
  else if !has_cjk then "zh"
  else if !has_cyrillic then "ru"
  else ""

let openai_content_to_string = function
  | `String s -> Some s
  | `List parts ->
      let buf = Buffer.create 256 in
      let any = ref false in
      List.iter (function
        | `Assoc fields ->
            (match List.assoc_opt "text" fields with
             | Some (`String s) ->
                 Buffer.add_string buf s; any := true
             | _ ->
                 (match List.assoc_opt "content" fields with
                  | Some (`String s) ->
                      Buffer.add_string buf s; any := true
                  | _ -> ()))
        | `String s -> Buffer.add_string buf s; any := true
        | _ -> ()) parts;
      if !any then Some (Buffer.contents buf) else None
  | _ -> None

let openai_system_prompt ~(target : string) ~(auto : bool) : string =
  if auto then begin
    let ui = ui_target_lang () in
    let ui_primary = primary_lang ui in
    let target_name = openai_language_name ui in
    let alt_name = openai_language_name (alternate_target_lang ui) in
    let same_name =
      if ui_primary = "zh" then "Chinese"
      else if ui_primary = "en" then "English"
      else target_name
    in
    Printf.sprintf
      "You are a translation engine. If the user's text is mainly %s, translate it into %s; otherwise translate it into %s. Preserve line breaks and output only the translation, without explanations, quotes or markdown."
      same_name alt_name target_name
  end else
    Printf.sprintf
      "You are a translation engine. Translate the user's text into %s. Preserve line breaks and output only the translation, without explanations, quotes or markdown."
      (openai_language_name target)

let openai_request ~(config : provider_config) ~(text : string)
    ~(target : string) ~(auto : bool) : (string, string) result =
  let cfg = normalize_config config in
  match config_error cfg with
  | Some err -> Error err
  | None ->
      let endpoint = openai_endpoint cfg.base_url in
      let headers = "Authorization: Bearer " ^ cfg.api_key in
      let system_prompt = openai_system_prompt ~target ~auto in
      let body =
        Yojson.Basic.to_string
          (`Assoc [
             ("model", `String cfg.model);
             ("messages",
              `List [
                `Assoc [ ("role", `String "system");
                         ("content", `String system_prompt) ];
                `Assoc [ ("role", `String "user");
                         ("content", `String text) ];
              ]);
           ])
      in
      match post_json ~url:endpoint ~headers ~body ~timeout_ms:60000 with
      | Error _ as err -> err
      | Ok response ->
          (try
             let json = Yojson.Basic.from_string response in
             match json with
             | `Assoc fields ->
                 (match List.assoc_opt "choices" fields with
                  | Some (`List (first :: _)) ->
                      let content =
                        match first with
                        | `Assoc cf ->
                            (match List.assoc_opt "message" cf with
                             | Some (`Assoc mf) ->
                                 (match List.assoc_opt "content" mf with
                                  | Some c -> openai_content_to_string c
                                  | None -> None)
                             | _ -> None)
                            |> (function
                                 | Some s -> Some s
                                 | None ->
                                     (match List.assoc_opt "text" cf with
                                      | Some (`String s) -> Some s
                                      | _ -> None))
                        | _ -> None
                      in
                      (match content with
                       | Some s ->
                           let translated = String.trim s in
                           if translated = "" then
                             Error "empty translation response"
                           else Ok translated
                       | None -> Error "invalid translation response")
                  | _ -> Error "invalid translation response")
             | _ -> Error "invalid translation response"
           with exn ->
             Error ("invalid translation response: " ^ Printexc.to_string exn))

(** 翻译文本。target_pref 为 "auto" 时按界面语言选择目标语言，
    若自动检测到的源语言与目标语言相同，则改译为另一语言（中↔英）。 *)
let translate ~(config : provider_config) ~(target_pref : string)
    ~(text : string) : (translation, string) result =
  let text = String.trim text in
  if text = "" then Error "empty text"
  else begin
    let input, truncated = truncate_chars ~max_chars text in
    let cfg = normalize_config config in
    let provider_name = provider_display_name cfg in
    let make translated detected target =
      Ok {
        source_text = input;
        translated_text = translated;
        detected_lang = detected;
        target_lang = target;
        provider = provider_name;
        truncated;
      }
    in
    match cfg.provider with
    | "openai" ->
        let do_req target ~auto =
          match openai_request ~config:cfg ~text:input ~target ~auto with
          | Error _ as err -> err
          | Ok translated ->
              let detected =
                if auto then guess_lang input else ""
              in
              let resolved_target =
                if not auto then target
                else
                  let g = primary_lang detected in
                  if g = "" then "auto"
                  else
                    let ui = ui_target_lang () in
                    if g = primary_lang ui then alternate_target_lang ui
                    else ui
              in
              make translated detected resolved_target
        in
        if target_pref = "auto" then
          do_req (ui_target_lang ()) ~auto:true
        else do_req target_pref ~auto:false
    | "deepl" ->
        let do_req target =
          match deepl_request ~config:cfg ~text:input ~target with
          | Error _ as err -> err
          | Ok (translated, detected) -> make translated detected target
        in
        if target_pref = "auto" then begin
          let ui_target = ui_target_lang () in
          let ui_target =
            match deepl_target_lang ui_target with
            | Some _ -> ui_target
            | None -> locale_target_lang ()
          in
          match do_req ui_target with
          | Error _ as err -> err
          | Ok r ->
              let src = primary_lang r.detected_lang in
              let tgt = primary_lang ui_target in
              let same = src <> "" && src = tgt in
              if same then do_req (alternate_target_lang ui_target)
              else Ok r
        end else do_req target_pref
    | _ ->
        let do_req target =
          match google_request ~text:input ~target with
          | Error _ as err -> err
          | Ok (translated, detected) -> make translated detected target
        in
        if target_pref = "auto" then begin
          let ui_target = ui_target_lang () in
          match do_req ui_target with
          | Error _ as err -> err
          | Ok r ->
              let src = primary_lang r.detected_lang in
              let tgt = primary_lang ui_target in
              let same = src <> "" && src = tgt in
              if same then do_req (alternate_target_lang ui_target)
              else Ok r
        end else do_req target_pref
  end
