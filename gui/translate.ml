(** 在线翻译服务客户端。

    支持三种翻译服务：
    - Google Translate 公开网页接口（无需 API key，需要网络连接）
    - DeepL API（需要 API key；以 :fx 结尾的 Free key 自动使用 api-free 端点）
    - OpenAI 兼容的 Chat Completions 接口（自定义 Base URL、模型与 API key，
      可用于 OpenAI / DeepSeek / 本地 Ollama 等兼容服务） *)

external http_post : string -> string -> string -> string -> int -> int * string
  = "caml_http_post"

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

(** 目标语言可选值；auto 表示根据界面语言自动在中/英之间互译 *)
let supported_targets =
  ["auto"; "zh-CN"; "zh-TW"; "en"; "ja"; "ko"; "fr"; "de"; "es"; "ru"]

let is_supported_target code = List.mem code supported_targets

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

let ui_target_lang () : string =
  match Locale.get_lang () with
  | Locale.Zh -> "zh-CN"
  | Locale.En -> "en"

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

let deepl_target_lang (code : string) : string =
  match String.trim code with
  | "zh-CN" -> "ZH-HANS"
  | "zh-TW" -> "ZH-HANT"
  | "en" -> "EN-US"
  | "ja" -> "JA"
  | "ko" -> "KO"
  | "fr" -> "FR"
  | "de" -> "DE"
  | "es" -> "ES"
  | "ru" -> "RU"
  | other -> String.uppercase_ascii other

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
    let endpoint = deepl_endpoint_for_key cfg.api_key in
    let headers = "Authorization: DeepL-Auth-Key " ^ cfg.api_key in
    let body =
      Yojson.Basic.to_string
        (`Assoc [
           ("text", `List [ `String text ]);
           ("target_lang", `String (deepl_target_lang target));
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
  match code with
  | "zh-CN" -> "Simplified Chinese"
  | "zh-TW" -> "Traditional Chinese"
  | "en" -> "English"
  | "ja" -> "Japanese"
  | "ko" -> "Korean"
  | "fr" -> "French"
  | "de" -> "German"
  | "es" -> "Spanish"
  | "ru" -> "Russian"
  | other -> other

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
  if auto then
    let ui = ui_target_lang () in
    if primary_lang ui = "zh" then
      "You are a translation engine. If the user's text is mainly Chinese, translate it into English; otherwise translate it into Simplified Chinese. Preserve line breaks and output only the translation, without explanations, quotes or markdown."
    else
      "You are a translation engine. If the user's text is mainly English, translate it into Simplified Chinese; otherwise translate it into English. Preserve line breaks and output only the translation, without explanations, quotes or markdown."
  else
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
                    if g = primary_lang ui then
                      (if primary_lang ui = "zh" then "en" else "zh-CN")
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
          match do_req ui_target with
          | Error _ as err -> err
          | Ok r ->
              let src = primary_lang r.detected_lang in
              let tgt = primary_lang ui_target in
              let same = src <> "" && src = tgt in
              if same then
                let alt = if tgt = "zh" then "en" else "zh-CN" in
                do_req alt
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
              if same then
                let alt = if tgt = "zh" then "en" else "zh-CN" in
                do_req alt
              else Ok r
        end else do_req target_pref
  end
