(** 国际化 / i18n 模块

    从 JSON 文件加载翻译，根据当前语言返回对应字符串。
    支持英文（默认）和中文。可通过 settings 表持久化语言偏好。

    API:
      type lang = En | Zh
      val tr  : string -> string           (* 简单键查找 *)
      val set_lang : lang -> unit
      val get_lang : unit -> lang
      val load_from_dir : string -> unit   (* 从目录加载所有 JSON 翻译文件 *)
      val lang_to_string : lang -> string
      val lang_from_string : string -> lang
*)

type lang = En | Zh

(** 当前语言 *)
let current_lang : lang ref = ref En

(** 英文翻译表（默认回退） *)
let en_table : (string, string) Hashtbl.t = Hashtbl.create 64

(** 中文翻译表 *)
let zh_table : (string, string) Hashtbl.t = Hashtbl.create 64

let set_lang (l : lang) =
  current_lang := l

let get_lang () = !current_lang

let lang_to_string = function
  | En -> "en"
  | Zh -> "zh"

let lang_from_string = function
  | "zh" -> Zh
  | _ -> En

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

(** 从目录加载翻译文件 *)
let load_from_dir (dir : string) =
  let load_lang (lang_name : string) (table : (string, string) Hashtbl.t) =
    let path = Filename.concat dir (lang_name ^ ".json") in
    try
      let json = Yojson.Basic.from_file path in
      _load_json_obj table json
    with exn ->
      Printf.eprintf "[Locale] Warning: cannot load %s: %s\n%!" path (Printexc.to_string exn)
  in
  load_lang "en" en_table;
  load_lang "zh" zh_table

(** 简单键查找：当前语言表 → en_table → key *)
let tr (key : string) : string =
  let table = match !current_lang with
    | En -> en_table
    | Zh -> zh_table
  in
  match Hashtbl.find_opt table key with
  | Some s -> s
  | None ->
      (* 回退到英文 *)
      (match Hashtbl.find_opt en_table key with
       | Some s -> s
       | None -> key)  (* 最后回退：返回键名本身 *)
