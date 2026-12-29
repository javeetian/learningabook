(** 课堂中继节点预设：从 JSON 配置加载可点击的中继地址列表。
    优先级：设置项 classroom_relay_presets → 环境变量 LABB_RELAY_PRESETS → 内置 assets/relay_presets.json。
    配置格式：
      {"presets": [
         {"label": "香港", "url": "wss://relay-hk.example.com/ws"},
         {"label_key": "classroom.relay_region_hk", "url": "wss://..."}
       ]}
    也支持纯字符串数组 ["wss://...", ...]；无效/重复 URL 会被忽略，最多返回 12 项。 *)

type preset = {
  rp_label : string;
  rp_url : string;
}

let max_presets = 12
let max_url_chars = 400
let max_label_chars = 80

let trim (s : string) = String.trim s

let valid_relay_url (s : string) : bool =
  let s = trim s in
  let lower = String.lowercase_ascii s in
  let starts p =
    String.length lower >= String.length p
    && String.sub lower 0 (String.length p) = p
  in
  (starts "ws://" || starts "wss://")
  && String.length s > 6
  && String.length s <= max_url_chars
  && not (String.exists (fun c -> c = ' ' || c = '\n' || c = '\r' || c = '\t') s)

let parse_json (j : Yojson.Basic.t) : preset list =
  let arr =
    match j with
    | `Assoc fields ->
        (match List.assoc_opt "presets" fields with
         | Some (`List xs) -> xs
         | _ -> [])
    | `List xs -> xs
    | _ -> []
  in
  let to_preset = function
    | `String raw ->
        let url = trim raw in
        if valid_relay_url url then
          Some { rp_label = url; rp_url = url }
        else None
    | `Assoc f ->
        let url =
          match List.assoc_opt "url" f with
          | Some (`String s) -> trim s
          | _ -> ""
        in
        if not (valid_relay_url url) then None
        else
          let label =
            match List.assoc_opt "label_key" f with
            | Some (`String key) when trim key <> "" -> Locale.tr (trim key)
            | _ ->
                (match List.assoc_opt "label" f with
                 | Some (`String s) when trim s <> "" ->
                     let s = trim s in
                     if String.length s > max_label_chars then
                       String.sub s 0 max_label_chars
                     else s
                 | _ -> url)
          in
          Some { rp_label = label; rp_url = url }
    | _ -> None
  in
  List.filter_map to_preset arr

let parse_string (s : string) : preset list =
  try parse_json (Yojson.Basic.from_string s) with _ -> []

let read_text_file (path : string) : string option =
  try
    if Sys.file_exists path && not (Sys.is_directory path) then begin
      let ic = open_in_bin path in
      Some
        (Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
           really_input_string ic (in_channel_length ic)))
    end else None
  with _ -> None

let read_file (path : string) : preset list =
  match read_text_file path with
  | Some data -> parse_string data
  | None -> []

(** 从设置文本/环境变量读取：以 [ 或 { 开头按 JSON 解析，否则按文件路径读取。 *)
let parse_source (s : string) : preset list =
  let s = trim s in
  if s = "" then []
  else if s.[0] = '[' || s.[0] = '{' then parse_string s
  else read_file s

let find_bundled_file () : string option =
  let rel = Filename.concat "assets" "relay_presets.json" in
  let rec find_up start =
    let dir =
      if Sys.file_exists start && not (Sys.is_directory start) then
        Filename.dirname start
      else start
    in
    let candidate = Filename.concat dir rel in
    if Sys.file_exists candidate && not (Sys.is_directory candidate) then
      Some candidate
    else
      let parent = Filename.dirname dir in
      if parent = dir || parent = "" then None else find_up parent
  in
  match find_up Sys.executable_name with
  | Some _ as p -> p
  | None when Sys.file_exists rel -> Some rel
  | None -> find_up (Sys.getcwd ())

let dedup_limit (ps : preset list) : preset list =
  let seen = Hashtbl.create 16 in
  ps
  |> List.filter (fun p ->
       if Hashtbl.mem seen p.rp_url then false
       else begin
         Hashtbl.add seen p.rp_url ();
         true
       end)
  |> List.filteri (fun i _ -> i < max_presets)

let load ?(override : string option = None) () : preset list =
  let from_override =
    match override with Some s -> parse_source s | None -> []
  in
  if from_override <> [] then dedup_limit from_override
  else
    let from_env =
      match Sys.getenv_opt "LABB_RELAY_PRESETS" with
      | Some s -> parse_source s
      | None -> []
    in
    if from_env <> [] then dedup_limit from_env
    else
      match find_bundled_file () with
      | Some path -> dedup_limit (read_file path)
      | None -> []
