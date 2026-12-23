(** 在线翻译服务客户端。

    使用 Google Translate 公开网页接口（无需 API key，需要网络连接）：
    POST https://translate.googleapis.com/translate_a/single
    表单参数 client=gtx / sl=auto / tl=<目标语言> / dt=t / q=<文本>。
    响应为嵌套 JSON 数组，逐段取译文拼接并读取自动检测到的源语言。 *)

external http_post : string -> string -> string -> int -> int * string
  = "caml_http_post"

type translation = {
  source_text : string;
  translated_text : string;
  detected_lang : string;
  target_lang : string;
  truncated : bool;
}

let endpoint = "https://translate.googleapis.com/translate_a/single"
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

let request_once ~(text : string) ~(target : string) :
    (string * string, string) result =
  let body =
    Printf.sprintf "client=gtx&sl=auto&tl=%s&dt=t&q=%s"
      (url_encode target) (url_encode text)
  in
  let status, response =
    http_post endpoint "application/x-www-form-urlencoded; charset=utf-8"
      body 15000
  in
  if status = 0 then
    Error
      (let msg = String.trim response in
       if msg = "" then "network error" else msg)
  else if status <> 200 then
    Error (Printf.sprintf "HTTP %d" status)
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

let ui_target_lang () : string =
  match Locale.get_lang () with
  | Locale.Zh -> "zh-CN"
  | Locale.En -> "en"

(** 翻译文本。target_pref 为 "auto" 时按界面语言选择目标语言，
    若自动检测到的源语言与目标语言相同，则改译为另一语言（中↔英）。 *)
let translate ~(target_pref : string) ~(text : string) :
    (translation, string) result =
  let text = String.trim text in
  if text = "" then Error "empty text"
  else begin
    let input, truncated = truncate_chars ~max_chars text in
    let do_req target =
      match request_once ~text:input ~target with
      | Error _ as err -> err
      | Ok (translated, detected) ->
          Ok {
            source_text = input;
            translated_text = translated;
            detected_lang = detected;
            target_lang = target;
            truncated;
          }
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
    end else
      do_req target_pref
  end
