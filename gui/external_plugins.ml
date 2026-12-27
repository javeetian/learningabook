(** 外部插件宿主（进程外 JSON-RPC 插件）：
    - 扫描 data_dir/plugins/<id>/manifest.json；
    - 管理外部插件子进程（stdin/stdout 逐行 JSON 协议）；
    - 收集声明式贡献（菜单 / 工具栏 / 快捷键 / 右键菜单项）与通用指令；
    - 具体界面贡献由 External_plugins_plugin 桥接到现有 GUI 插件框架。

    协议约定（每行一个 JSON 对象，UTF-8）：
      宿主 -> 插件：
        {"type":"init","api_version":1,"host_version":"...","language":"...","theme":"...",...}
        {"type":"event","name":"book_open",...} / "book_close" / "page_change" /
          "theme_change" / "language_change" / "selection_change"
        {"type":"invoke","id":"menu id","plugin_id":"...","context":{...}}
        {"type":"shutdown"}
      插件 -> 宿主：
        {"type":"register","menu_items":[...],"toolbar_items":[...],
         "shortcuts":[...],"selection_items":[...],
         "name":"...","description":"..."}   （可多次发送以更新）
        {"type":"commands","commands":[{"cmd":"notify","message":"..."}, ...]}
        {"type":"response","commands":[...]}   （与 commands 等价） *)

let api_version = 1
let manifest_filename = "manifest.json"
let setting_key_prefix = "plugin.external."

external job_attach_pid : int -> int64 = "caml_job_attach_pid"
external job_close : int64 -> unit = "caml_job_close"

(* ── 数据结构 ── *)

type manifest = {
  m_id : string;
  m_name : string;
  m_version : string;
  m_description : string;
  m_author : string;
  m_api_version : int;
  m_min_app_version : string;
  m_runtime : string;
  m_entrypoint : string;
  m_args : string list;
  m_permissions : string list;
  m_sha256 : string option;
  m_signature_pk : string option;  (* 声明了签名时的公钥 hex，校验由 Plugin_signing 完成 *)
  m_abi : string option;           (* 原生 .cmxs 插件的 SDK ABI *)
}

type menu_contribution = {
  mc_id : string;
  mc_label : string;
  mc_label_key : string option;
  mc_section : string;   (* plugins / tools / file / view / settings / help *)
  mc_order : int;
}

type toolbar_contribution = {
  tc_id : string;
  tc_label : string;
  tc_label_key : string option;
  tc_order : int;
  tc_active : bool;
}

type shortcut_contribution = {
  sc_id : string;
  sc_key : string;       (* SDL key name，如 K / F3 / space *)
  sc_ctrl : bool;
  sc_shift : bool;
}

type selection_contribution = {
  selc_id : string;
  selc_label : string;
  selc_label_key : string option;
  selc_order : int;
}

type table_column = {
  tc_label : string;
  tc_label_key : string option;
}

type table_cell = {
  tcell_text : string;
  tcell_key : string option;
}

type panel_item = {
  pi_kind : string;      (* heading / text / kv / button / progress / table / image /
                            separator / spacer / row / column / card *)
  pi_id : string;
  pi_text : string;
  pi_text_key : string option;
  pi_label : string;
  pi_label_key : string option;
  pi_value : string;
  pi_value_key : string option;
  pi_action : string;
  pi_percent : float;    (* progress 0..100 *)
  pi_animated : bool;    (* progress 平滑动画 *)
  pi_columns : table_column list;
  pi_rows : table_cell list list;
  pi_sortable : bool;    (* table 表头可点击排序（通过 invoke 通知插件） *)
  pi_sort_column : int;  (* 当前排序列表头（-1 无），用于显示 ▲/▼ *)
  pi_sort_desc : bool;
  pi_sort_action : string;
  pi_path : string;      (* image 相对插件目录路径 *)
  pi_url : string;       (* image 网络地址 http/https *)
  pi_width : int;        (* image 可选宽高，<=0 表示自适应 *)
  pi_height : int;
  pi_children : panel_item list;  (* row / column / card 子项 *)
  pi_flex : float;       (* row 子项宽度权重 *)
  pi_gap : int;          (* 容器间距，-1 表示使用默认 *)
  pi_padding : int;      (* card 内边距 *)
  pi_size : int;         (* spacer 高度 *)
  pi_align : string;     (* left / center / right *)
}

(* 声明式弹窗表单控件 *)
type dialog_input_spec = {
  di_id : string;
  di_label : string;
  di_label_key : string option;
  di_placeholder : string;
  di_value : string;
  di_max_chars : int;
}

type dialog_checkbox_spec = {
  dcb_id : string;
  dcb_label : string;
  dcb_label_key : string option;
  dcb_checked : bool;
}

type dialog_select_option = {
  dso_value : string;
  dso_label : string;
  dso_label_key : string option;
}

type dialog_select_spec = {
  dsel_id : string;
  dsel_label : string;
  dsel_label_key : string option;
  dsel_value : string;
  dsel_options : dialog_select_option list;
}

type dialog_multiselect_spec = {
  dms_id : string;
  dms_label : string;
  dms_label_key : string option;
  dms_values : string list;
  dms_options : dialog_select_option list;
}

type dialog_control =
  | Dialog_input of dialog_input_spec
  | Dialog_checkbox of dialog_checkbox_spec
  | Dialog_select of dialog_select_spec
  | Dialog_multiselect of dialog_multiselect_spec

type panel = {
  pn_id : string;
  pn_title : string;
  pn_title_key : string option;
  pn_items : panel_item list;
}

type contributions = {
  menu : menu_contribution list;
  toolbar : toolbar_contribution list;
  shortcuts : shortcut_contribution list;
  selection : selection_contribution list;
  left_sidebar : panel option;
  right_tabs : panel list;
}

let empty_contributions : contributions = {
  menu = [];
  toolbar = [];
  shortcuts = [];
  selection = [];
  left_sidebar = None;
  right_tabs = [];
}

type plugin_status =
  | Stopped
  | Starting
  | Running
  | Failed of string

type process_handle = {
  ph_pid : int;
  ph_out : out_channel;     (* 宿主 -> 插件 stdin *)
  ph_in : in_channel;       (* 插件 stdout -> 宿主 *)
  mutable ph_stopping : bool;
  ph_job : int64;           (* Windows Job Object 句柄，0 表示未启用 *)
}

type plugin_state = {
  ps_id : string;
  ps_dir : string;
  mutable ps_manifest : manifest option;
  mutable ps_enabled : bool;
  mutable ps_status : plugin_status;
  mutable ps_contributions : contributions;
  mutable ps_proc : process_handle option;
  mutable ps_error : string option;
  mutable ps_display_name : string option;
  mutable ps_display_desc : string option;
  mutable ps_consent_ok : bool;
  mutable ps_signer : string option;  (* 已验证的签名公钥 hex *)
  mutable ps_watch_stamp : float;     (* 开发监视：插件目录最新修改时间 *)
  mutable ps_native_running : bool;   (* ocaml-cmxs 原生插件是否已加载激活 *)
  mutable ps_i18n : (string, (string, string) Hashtbl.t) Hashtbl.t;
}

type plugin_summary = {
  s_id : string;
  s_name : string;
  s_version : string;
  s_description : string;
  s_author : string;
  s_enabled : bool;
  s_running : bool;
  s_error : string option;
  s_dir : string;
  s_valid : bool;
  s_permissions : string list;
  s_consent_ok : bool;
  s_signed : bool;
  s_signer : string option;
  s_runtime : string;
}

(* ── 全局状态 ── *)

let plugins : (string, plugin_state) Hashtbl.t = Hashtbl.create 8
let plugin_order : string list ref = ref []
let data_dir_ref : string option ref = ref None
let host_version_ref : string ref = ref "1.2.0.0"
let host_language_ref : string ref = ref "en"
let host_theme_ref : string ref = ref "light"
let gui_ready_ref : bool ref = ref false
let refresh_ui_ref : (unit -> unit) ref = ref (fun () -> ())
let execute_commands_ref : (string -> Yojson.Basic.t list -> unit) ref =
  ref (fun _ _ -> ())
let get_setting_ref : (string -> string option) ref = ref (fun _ -> None)

(* ── 权限模型 ── *)

let known_permissions = [
  "reader.books";
  "reader.selection";
  "ui.menu";
  "ui.toolbar";
  "ui.shortcut";
  "ui.selection_menu";
  "ui.panel";
  "ui.dialog";
  "network";
]

(** 空权限列表视为旧版无限制插件；声明了权限的插件只拥有列出的能力 *)
let manifest_has_permission (m : manifest) (perm : string) : bool =
  m.m_permissions = [] || List.mem perm m.m_permissions

let state_has_permission (st : plugin_state) (perm : string) : bool =
  match st.ps_manifest with
  | Some m -> manifest_has_permission m perm
  | None -> false

let plugin_has_permission (id : string) (perm : string) : bool =
  match Hashtbl.find_opt plugins id with
  | Some st -> state_has_permission st perm
  | None -> false

let permissions_allow_command (perms : string list) (cmd : string) : bool =
  let all = perms = [] in
  match String.lowercase_ascii (String.trim cmd) with
  | "notify" | "show_dialog" -> all || List.mem "ui.dialog" perms
  | _ -> true

let plugin_allows_command (id : string) (cmd : string) : bool =
  match Hashtbl.find_opt plugins id with
  | Some st ->
      (match st.ps_manifest with
       | Some m -> permissions_allow_command m.m_permissions cmd
       | None -> false)
  | None -> false

(** 按 manifest 声明的权限裁剪贡献点：非空权限列表只保留对应能力 *)
let filter_contributions (permissions : string list)
    (c : contributions) : contributions =
  let ok perm = permissions = [] || List.mem perm permissions in
  {
    menu = if ok "ui.menu" then c.menu else [];
    toolbar = if ok "ui.toolbar" then c.toolbar else [];
    shortcuts = if ok "ui.shortcut" then c.shortcuts else [];
    selection = if ok "ui.selection_menu" then c.selection else [];
    left_sidebar = if ok "ui.panel" then c.left_sidebar else None;
    right_tabs = if ok "ui.panel" then c.right_tabs else [];
  }

type incoming =
  | Line of string * int * string
  | Eof of string * int
  | Reader_error of string * int * string

let incoming_mutex = Mutex.create ()
let incoming_queue : incoming Queue.t = Queue.create ()

let enqueue msg =
  Mutex.lock incoming_mutex;
  Queue.add msg incoming_queue;
  Mutex.unlock incoming_mutex

let drain_incoming () =
  Mutex.lock incoming_mutex;
  let acc = ref [] in
  while not (Queue.is_empty incoming_queue) do
    acc := Queue.take incoming_queue :: !acc
  done;
  Mutex.unlock incoming_mutex;
  List.rev !acc

(* ── JSON 工具 ── *)

let str_field k fields default =
  match List.assoc_opt k fields with
  | Some (`String s) -> s
  | _ -> default

let int_field k fields default =
  match List.assoc_opt k fields with
  | Some (`Int i) -> i
  | Some (`Float f) -> int_of_float f
  | _ -> default

let bool_field k fields default =
  match List.assoc_opt k fields with
  | Some (`Bool b) -> b
  | _ -> default

let list_field k fields =
  match List.assoc_opt k fields with
  | Some (`List xs) -> xs
  | _ -> []

let string_list_field k fields =
  list_field k fields
  |> List.filter_map (function `String s -> Some s | _ -> None)

let valid_id (s : string) : bool =
  s <> "" && String.length s <= 80
  && String.for_all (fun c ->
       (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
       || (c >= '0' && c <= '9') || c = '.' || c = '_' || c = '-') s

let version_parts (s : string) : int list =
  let ints =
    String.split_on_char '.' (String.trim s)
    |> List.map (fun p -> Option.value ~default:0 (int_of_string_opt (String.trim p)))
  in
  let rec take n = function
    | [] -> []
    | x :: xs -> if n <= 0 then [] else x :: take (n - 1) xs
  in
  let parts = take 4 ints in
  let rec pad n acc = if n <= 0 then List.rev acc else pad (n - 1) (0 :: acc) in
  if List.length parts >= 4 then parts
  else pad (4 - List.length parts) (List.rev parts)

let compare_versions (a : string) (b : string) : int =
  let rec cmp xs ys =
    match xs, ys with
    | [], [] -> 0
    | x :: xs', y :: ys' ->
        if x <> y then compare x y else cmp xs' ys'
    | _ -> 0
  in
  cmp (version_parts a) (version_parts b)

exception Manifest_error of string

let fail_manifest fmt = Printf.ksprintf (fun s -> raise (Manifest_error s)) fmt

let parse_manifest (json : Yojson.Basic.t) : (manifest, string) result =
  try
    let fields = match json with
      | `Assoc fs -> fs
      | _ -> fail_manifest "manifest root must be a JSON object"
    in
    let req_string k =
      match List.assoc_opt k fields with
      | Some (`String s) when String.trim s <> "" -> String.trim s
      | _ -> fail_manifest "manifest missing string field: %s" k
    in
    let id = req_string "id" in
    if not (valid_id id) then
      fail_manifest "invalid plugin id (allowed: letters, digits, . _ -): %s" id;
    let name = str_field "name" fields id in
    let version = str_field "version" fields "0.0.0" in
    let description = str_field "description" fields "" in
    let author = str_field "author" fields "" in
    let api_v =
      match List.assoc_opt "api_version" fields with
      | Some (`Int i) -> i
      | _ -> fail_manifest "manifest missing integer field: api_version"
    in
    if api_v <> api_version then
      fail_manifest "unsupported api_version %d (host supports %d)"
        api_v api_version;
    let runtime = str_field "runtime" fields "process" in
    if runtime <> "process" && runtime <> "ocaml-cmxs" then
      fail_manifest
        "unsupported runtime '%s' (supported: process, ocaml-cmxs)" runtime;
    let abi =
      match List.assoc_opt "abi" fields with
      | Some (`String s) when String.trim s <> "" -> Some (String.trim s)
      | _ ->
          (match List.assoc_opt "abi_version" fields with
           | Some (`String s) when String.trim s <> "" -> Some (String.trim s)
           | _ -> None)
    in
    if runtime = "ocaml-cmxs" then begin
      match abi with
      | Some a when a = Plugin_sdk.abi_version -> ()
      | Some a ->
          fail_manifest
            "unsupported native plugin ABI '%s' (host requires '%s')"
            a Plugin_sdk.abi_version
      | None ->
          fail_manifest
            "native plugin manifest missing abi field (expected '%s')"
            Plugin_sdk.abi_version
    end;
    let entrypoint = req_string "entrypoint" in
    let min_app_version = str_field "min_app_version" fields "0.0.0.0" in
    if compare_versions min_app_version !host_version_ref > 0 then
      fail_manifest "requires app version >= %s (current %s)"
        min_app_version !host_version_ref;
    let args = string_list_field "args" fields in
    let permissions = string_list_field "permissions" fields in
    let is_hex_string s =
      (let ok = ref true in
       String.iter (fun c ->
         if not ((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) then
           ok := false) s;
       !ok)
    in
    let sha256 =
      match List.assoc_opt "sha256" fields with
      | None -> None
      | Some (`String s) ->
          let h = String.lowercase_ascii (String.trim s) in
          if String.length h <> 64 || not (is_hex_string h) then
            fail_manifest "invalid sha256 field (expected 64 hex characters)";
          Some h
      | Some _ -> fail_manifest "sha256 field must be a string"
    in
    let signature_pk =
      match List.assoc_opt "signature" fields with
      | None -> None
      | Some (`Assoc sf) ->
          let req_sig_str k =
            match List.assoc_opt k sf with
            | Some (`String s) -> String.trim s
            | _ -> fail_manifest "signature.%s must be a string" k
          in
          let alg = String.lowercase_ascii (req_sig_str "algorithm") in
          if alg <> "ed25519" then
            fail_manifest "unsupported signature algorithm: %s" alg;
          let pk = String.lowercase_ascii (req_sig_str "public_key") in
          let value = String.lowercase_ascii (req_sig_str "value") in
          if String.length pk <> 64 || not (is_hex_string pk) then
            fail_manifest "invalid signature.public_key (expected 64 hex chars)";
          if String.length value <> 128 || not (is_hex_string value) then
            fail_manifest "invalid signature.value (expected 128 hex chars)";
          Some pk
      | Some _ -> fail_manifest "signature field must be an object"
    in
    Ok {
      m_id = id;
      m_name = name;
      m_version = version;
      m_description = description;
      m_author = author;
      m_api_version = api_v;
      m_min_app_version = min_app_version;
      m_runtime = runtime;
      m_entrypoint = entrypoint;
      m_args = args;
      m_permissions = permissions;
      m_sha256 = sha256;
      m_signature_pk = signature_pk;
      m_abi = abi;
    }
  with Manifest_error msg -> Error msg

let opt_string_field k fields =
  match List.assoc_opt k fields with
  | Some (`String s) when String.trim s <> "" -> Some (String.trim s)
  | _ -> None

let parse_json_scalar = function
  | `String s -> s
  | `Int i -> string_of_int i
  | `Float f -> Printf.sprintf "%g" f
  | `Bool b -> if b then "true" else "false"
  | _ -> ""

let parse_table_column (json : Yojson.Basic.t) : table_column option =
  match json with
  | `String s ->
      let s = String.trim s in
      if s = "" then None else Some { tc_label = s; tc_label_key = None }
  | `Assoc f ->
      let label =
        let l = str_field "label" f "" in
        if l <> "" then l else str_field "text" f ""
      in
      let key = opt_string_field "label_key" f in
      let key =
        if key <> None then key else opt_string_field "text_key" f
      in
      if String.trim label = "" && key = None then None
      else Some { tc_label = label; tc_label_key = key }
  | _ -> None

let parse_table_cell (json : Yojson.Basic.t) : table_cell =
  match json with
  | `Assoc f ->
      let text =
        let t = str_field "text" f "" in
        if t <> "" then t else str_field "label" f ""
      in
      let key = opt_string_field "text_key" f in
      let key =
        if key <> None then key else opt_string_field "label_key" f
      in
      { tcell_text = text; tcell_key = key }
  | other -> { tcell_text = parse_json_scalar other; tcell_key = None }

let parse_percent_field (fields : (string * Yojson.Basic.t) list) : float =
  let parse = function
    | `Int i -> Some (float_of_int i)
    | `Float f -> Some f
    | `String s -> float_of_string_opt (String.trim s)
    | _ -> None
  in
  let raw =
    match List.assoc_opt "percent" fields with
    | Some v -> parse v
    | None ->
        (match List.assoc_opt "value" fields with
         | Some v -> parse v
         | None -> None)
  in
  match raw with
  | Some x -> max 0.0 (min 100.0 x)
  | None -> 0.0

let rec parse_panel_item (json : Yojson.Basic.t) : panel_item option =
  match json with
  | `Assoc f ->
      let kind = String.lowercase_ascii (String.trim (str_field "kind" f "text")) in
      let action = str_field "action" f "" in
      if kind = "button" && action = "" then None
      else
        let int_of_json_opt k default =
          match List.assoc_opt k f with
          | Some (`Int i) -> i
          | Some (`Float x) -> int_of_float x
          | Some (`String s) ->
              Option.value ~default (int_of_string_opt (String.trim s))
          | _ -> default
        in
        let float_of_json_opt k default =
          match List.assoc_opt k f with
          | Some (`Int i) -> float_of_int i
          | Some (`Float x) -> x
          | Some (`String s) ->
              Option.value ~default (float_of_string_opt (String.trim s))
          | _ -> default
        in
        let columns =
          list_field "columns" f |> List.filter_map parse_table_column
        in
        let rows =
          list_field "rows" f
          |> List.filter_map (function
               | `List cells ->
                   Some (List.map parse_table_cell cells)
               | _ -> None)
        in
        let path =
          let p = str_field "path" f "" in
          if p <> "" then p else str_field "src" f ""
        in
        let label =
          let l = str_field "label" f "" in
          if l <> "" then l else str_field "title" f ""
        in
        let label_key =
          match opt_string_field "label_key" f with
          | Some k -> Some k
          | None -> opt_string_field "title_key" f
        in
        let children =
          list_field "items" f |> List.filter_map parse_panel_item
        in
        let padding =
          match List.assoc_opt "padding" f with
          | Some (`Int i) -> i
          | Some (`Float x) -> int_of_float x
          | _ -> 10
        in
        let gap =
          match List.assoc_opt "gap" f with
          | Some (`Int i) -> i
          | Some (`Float x) -> int_of_float x
          | _ -> -1
        in
        let size =
          match List.assoc_opt "size" f with
          | Some (`Int i) -> i
          | Some (`Float x) -> int_of_float x
          | _ ->
              (match List.assoc_opt "height" f with
               | Some (`Int i) -> i
               | _ -> 8)
        in
        let sort_action =
          let s = str_field "sort_action" f "" in
          if s <> "" then s else action
        in
        Some {
          pi_kind = kind;
          pi_id = str_field "id" f "";
          pi_text = str_field "text" f "";
          pi_text_key = opt_string_field "text_key" f;
          pi_label = label;
          pi_label_key = label_key;
          pi_value = str_field "value" f "";
          pi_value_key = opt_string_field "value_key" f;
          pi_action = action;
          pi_percent = parse_percent_field f;
          pi_animated = bool_field "animated" f false;
          pi_columns = columns;
          pi_rows = rows;
          pi_sortable = bool_field "sortable" f false;
          pi_sort_column = int_of_json_opt "sort_column" (-1);
          pi_sort_desc = bool_field "sort_desc" f false;
          pi_sort_action = sort_action;
          pi_path = path;
          pi_url = String.trim (str_field "url" f "");
          pi_width = int_of_json_opt "width" 0;
          pi_height = int_of_json_opt "height" 0;
          pi_children = children;
          pi_flex = max 0.01 (float_of_json_opt "flex" 1.0);
          pi_gap = gap;
          pi_padding = max 0 padding;
          pi_size = max 1 size;
          pi_align = String.lowercase_ascii (String.trim (str_field "align" f "left"));
        }
  | _ -> None

let parse_dialog_input ?(default_id = "input")
    (f : (string * Yojson.Basic.t) list) : dialog_input_spec =
  let id = String.trim (str_field "id" f "") in
  let max_chars =
    match List.assoc_opt "max_chars" f with
    | Some (`Int i) -> max 1 (min 500 i)
    | _ -> 200
  in
  {
    di_id = (if id = "" then default_id else id);
    di_label = str_field "label" f "";
    di_label_key = opt_string_field "label_key" f;
    di_placeholder = str_field "placeholder" f "";
    di_value = str_field "value" f "";
    di_max_chars = max_chars;
  }

let parse_select_option (json : Yojson.Basic.t) : dialog_select_option option =
  match json with
  | `String s ->
      if s = "" then None
      else Some { dso_value = s; dso_label = s; dso_label_key = None }
  | `Assoc f ->
      let value = str_field "value" f "" in
      let label = str_field "label" f "" in
      let label_key = opt_string_field "label_key" f in
      let label =
        if label <> "" then label
        else if value <> "" then value
        else Option.value ~default:"" label_key
      in
      let value = if value <> "" then value else label in
      if value = "" && label = "" then None
      else
        Some {
          dso_value = value;
          dso_label = label;
          dso_label_key = label_key;
        }
  | _ -> None

let parse_dialog_control (json : Yojson.Basic.t) : dialog_control option =
  match json with
  | `Assoc f ->
      let kind = String.lowercase_ascii (String.trim (str_field "kind" f "input")) in
      (match kind with
       | "checkbox" | "check" ->
           let id = String.trim (str_field "id" f "") in
           Some (Dialog_checkbox {
             dcb_id = (if id = "" then "checkbox" else id);
             dcb_label = str_field "label" f "";
             dcb_label_key = opt_string_field "label_key" f;
             dcb_checked = bool_field "checked" f false;
           })
       | "select" | "dropdown" | "choice" ->
           let id = String.trim (str_field "id" f "") in
           let options =
             list_field "options" f |> List.filter_map parse_select_option
           in
           let value = str_field "value" f "" in
           let value =
             if value <> ""
                && List.exists (fun o -> o.dso_value = value) options
             then value
             else
               match options with
               | o :: _ -> o.dso_value
               | [] -> value
           in
           Some (Dialog_select {
             dsel_id = (if id = "" then "select" else id);
             dsel_label = str_field "label" f "";
             dsel_label_key = opt_string_field "label_key" f;
             dsel_value = value;
             dsel_options = options;
           })
       | "multiselect" | "multi_select" | "multi-select" | "checkboxes" ->
           let id = String.trim (str_field "id" f "") in
           let options =
             list_field "options" f |> List.filter_map parse_select_option
           in
           let raw_values =
             let read j =
               match j with
               | `List xs ->
                   List.filter_map
                     (function `String s -> Some s | _ -> None) xs
               | `String s -> [s]
               | _ -> []
             in
             match List.assoc_opt "values" f with
             | Some j -> read j
             | None ->
                 (match List.assoc_opt "value" f with
                  | Some j -> read j
                  | None -> [])
           in
           let seen = Hashtbl.create 8 in
           let values =
             raw_values
             |> List.filter (fun s ->
                  List.exists (fun o -> o.dso_value = s) options
                  && not (Hashtbl.mem seen s)
                  && (Hashtbl.add seen s (); true))
           in
           Some (Dialog_multiselect {
             dms_id = (if id = "" then "multiselect" else id);
             dms_label = str_field "label" f "";
             dms_label_key = opt_string_field "label_key" f;
             dms_values = values;
             dms_options = options;
           })
       | _ -> Some (Dialog_input (parse_dialog_input f)))
  | _ -> None

(** 解析 show_dialog 的表单控件：兼容旧的单个 input 对象，同时支持
    controls 数组（kind = input / checkbox / select / multiselect）。控件按声明顺序排列。 *)
let parse_dialog_controls (fields : (string * Yojson.Basic.t) list) :
    dialog_control list =
  let legacy =
    match List.assoc_opt "input" fields with
    | Some (`Assoc f) ->
        [Dialog_input (parse_dialog_input ~default_id:"input" f)]
    | _ -> []
  in
  let extra =
    list_field "controls" fields |> List.filter_map parse_dialog_control
  in
  legacy @ extra

let parse_panel ?(default_id = "panel") (json : Yojson.Basic.t) : panel option =
  match json with
  | `Assoc f ->
      let id = str_field "id" f default_id in
      let title = str_field "title" f id in
      let items =
        list_field "items" f |> List.filter_map parse_panel_item
      in
      Some {
        pn_id = id;
        pn_title = title;
        pn_title_key = opt_string_field "title_key" f;
        pn_items = items;
      }
  | _ -> None

let parse_contributions (json : Yojson.Basic.t) : contributions =
  match json with
  | `Assoc fields ->
      let fields =
        match List.assoc_opt "contributions" fields with
        | Some (`Assoc cf) -> cf
        | _ -> fields
      in
      let menu =
        list_field "menu_items" fields
        |> List.filter_map (function
             | `Assoc f ->
                 let id = str_field "id" f "" in
                 if id = "" then None
                 else
                   Some {
                     mc_id = id;
                     mc_label = str_field "label" f id;
                     mc_label_key = opt_string_field "label_key" f;
                     mc_section = str_field "section" f "plugins";
                     mc_order = int_field "order" f 100;
                   }
             | _ -> None)
      in
      let toolbar =
        list_field "toolbar_items" fields
        |> List.filter_map (function
             | `Assoc f ->
                 let id = str_field "id" f "" in
                 if id = "" then None
                 else
                   Some {
                     tc_id = id;
                     tc_label = str_field "label" f id;
                     tc_label_key = opt_string_field "label_key" f;
                     tc_order = int_field "order" f 100;
                     tc_active = bool_field "active" f false;
                   }
             | _ -> None)
      in
      let shortcuts =
        list_field "shortcuts" fields
        |> List.filter_map (function
             | `Assoc f ->
                 let id = str_field "id" f "" in
                 let key = str_field "key" f "" in
                 if id = "" || key = "" then None
                 else
                   Some {
                     sc_id = id;
                     sc_key = key;
                     sc_ctrl = bool_field "ctrl" f false;
                     sc_shift = bool_field "shift" f false;
                   }
             | _ -> None)
      in
      let selection =
        list_field "selection_items" fields
        |> List.filter_map (function
             | `Assoc f ->
                 let id = str_field "id" f "" in
                 if id = "" then None
                 else
                   Some {
                     selc_id = id;
                     selc_label = str_field "label" f id;
                     selc_label_key = opt_string_field "label_key" f;
                     selc_order = int_field "order" f 200;
                   }
             | _ -> None)
      in
      let left_sidebar =
        match List.assoc_opt "left_sidebar" fields with
        | Some (`Assoc _ as j) -> parse_panel ~default_id:"left" j
        | _ -> None
      in
      let right_tabs =
        list_field "right_sidebar_tabs" fields
        |> List.mapi (fun i j -> parse_panel ~default_id:("tab" ^ string_of_int i) j)
        |> List.filter_map (fun x -> x)
      in
      { menu; toolbar; shortcuts; selection; left_sidebar; right_tabs }
  | _ -> empty_contributions

(* ── 文件与目录 ── *)

let read_file (path : string) : string =
  let ic = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
    let n = in_channel_length ic in
    really_input_string ic n)

let write_file (path : string) (content : string) : unit =
  let oc = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out_noerr oc) (fun () ->
    output_string oc content)

let rec mkdir_p (dir : string) =
  if Sys.file_exists dir then
    if Sys.is_directory dir then () else failwith (dir ^ " is not a directory")
  else begin
    mkdir_p (Filename.dirname dir);
    (try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  end

let rec remove_dir_rec (dir : string) : bool =
  try
    if Sys.is_directory dir then begin
      let names = Sys.readdir dir in
      Array.iter (fun name ->
        let p = Filename.concat dir name in
        if Sys.is_directory p then ignore (remove_dir_rec p)
        else (try Sys.remove p with _ -> ())
      ) names;
      Unix.rmdir dir
    end else
      Sys.remove dir;
    true
  with _ -> false

let plugin_root () : string =
  match !data_dir_ref with
  | Some d -> Filename.concat d "plugins"
  | None -> "plugins"

(* ── 插件注册与状态 ── *)

let load_json_string_table (path : string) : (string, string) Hashtbl.t =
  let tbl = Hashtbl.create 16 in
  (try
     match Yojson.Basic.from_file path with
     | `Assoc pairs ->
         List.iter (fun (k, v) ->
           match v with
           | `String s -> Hashtbl.replace tbl k s
           | _ -> ()) pairs
     | _ -> ()
   with _ -> ());
  tbl

let load_plugin_i18n (dir : string) : (string, (string, string) Hashtbl.t) Hashtbl.t =
  let tables = Hashtbl.create 4 in
  let i18n_dir = Filename.concat dir "i18n" in
  (try
     Sys.readdir i18n_dir
     |> Array.iter (fun f ->
          let lower = String.lowercase_ascii f in
          if Filename.check_suffix lower ".json" then
            let code = Filename.chop_suffix lower ".json" in
            let code = Locale.normalize_lang_code code in
            let path = Filename.concat i18n_dir f in
            Hashtbl.replace tables code (load_json_string_table path))
   with _ -> ());
  tables

let plugin_tr (id : string) (key : string) (fallback : string) : string =
  match Hashtbl.find_opt plugins id with
  | None -> Locale.display_current fallback
  | Some st ->
      let lang = Locale.normalize_lang_code !host_language_ref in
      let lookup code =
        match Hashtbl.find_opt st.ps_i18n code with
        | Some t -> Hashtbl.find_opt t key
        | None -> None
      in
      let raw =
        match lookup lang with
        | Some s -> s
        | None ->
            (match lookup "en" with
             | Some s -> s
             | None -> fallback)
      in
      Locale.display_current raw

let plugin_i18n_assoc (st : plugin_state) : Yojson.Basic.t =
  let merged = Hashtbl.create 32 in
  (match Hashtbl.find_opt st.ps_i18n "en" with
   | Some t -> Hashtbl.iter (fun k v -> Hashtbl.replace merged k v) t
   | None -> ());
  let lang = Locale.normalize_lang_code !host_language_ref in
  (match Hashtbl.find_opt st.ps_i18n lang with
   | Some t -> Hashtbl.iter (fun k v -> Hashtbl.replace merged k v) t
   | None -> ());
  `Assoc (Hashtbl.fold (fun k v acc -> (k, `String v) :: acc) merged [])

let clear_runtime () =
  Hashtbl.clear plugins;
  plugin_order := []

(** 插件目录最新修改时间（忽略日志/编译缓存等生成文件），用于开发热重载 *)
let plugin_dir_stamp (dir : string) : float =
  let rec walk d acc =
    try
      Sys.readdir d
      |> Array.fold_left (fun acc name ->
           if name = "plugin.log" || name = "__pycache__"
              || name = ".git" || name = "dist"
              || Filename.check_suffix name ".pyc"
           then acc
           else
             let full = Filename.concat d name in
             let is_dir = try Sys.is_directory full with _ -> false in
             if is_dir then walk full acc
             else
               let m =
                 try (Unix.stat full).Unix.st_mtime with _ -> 0.0
               in
               if m > acc then m else acc) acc
    with _ -> acc
  in
  walk dir 0.0

let scan_plugins ~(data_dir : string) ~(host_version : string) : unit =
  clear_runtime ();
  data_dir_ref := Some data_dir;
  host_version_ref := host_version;
  let root = Filename.concat data_dir "plugins" in
  (try mkdir_p root with _ -> ());
  let dirs =
    try Sys.readdir root |> Array.to_list
    with _ -> []
  in
  let dirs = List.sort String.compare dirs in
  List.iter (fun name ->
    let dir = Filename.concat root name in
    let is_dir = try Sys.is_directory dir with _ -> false in
    if is_dir then begin
      let manifest_path = Filename.concat dir manifest_filename in
      if Sys.file_exists manifest_path then begin
        let dir_stamp = plugin_dir_stamp dir in
        let parsed =
          try
            let json = Yojson.Basic.from_file manifest_path in
            parse_manifest json
          with exn -> Error ("cannot read manifest.json: " ^ Printexc.to_string exn)
        in
        match parsed with
        | Ok m ->
            let sig_check =
              match m.m_signature_pk with
              | None -> Ok None
              | Some _ ->
                  (match Plugin_signing.verify_dir dir with
                   | Plugin_signing.Valid pk -> Ok (Some pk)
                   | Plugin_signing.Invalid msg ->
                       Error ("invalid plugin signature: " ^ msg)
                   | Plugin_signing.Unsigned ->
                       Error "invalid plugin signature: missing signature data")
            in
            (match sig_check with
             | Error msg ->
                 let st = {
                   ps_id = name; ps_dir = dir; ps_manifest = None;
                   ps_enabled = false; ps_status = Failed msg;
                   ps_contributions = empty_contributions; ps_proc = None;
                   ps_error = Some msg;
                   ps_display_name = None; ps_display_desc = None;
                   ps_consent_ok = false; ps_signer = None;
                   ps_watch_stamp = dir_stamp;
                   ps_native_running = false;
                   ps_i18n = load_plugin_i18n dir;
                 } in
                 Hashtbl.replace plugins name st;
                 plugin_order := !plugin_order @ [name]
             | Ok signer ->
                 if Hashtbl.mem plugins m.m_id then begin
                   let id = name in
                   let st = {
                     ps_id = id; ps_dir = dir; ps_manifest = None;
                     ps_enabled = false; ps_status = Failed "duplicate plugin id";
                     ps_contributions = empty_contributions; ps_proc = None;
                     ps_error = Some ("duplicate plugin id: " ^ m.m_id);
                     ps_display_name = None; ps_display_desc = None;
                     ps_consent_ok = false; ps_signer = None;
                   ps_watch_stamp = dir_stamp;
                   ps_native_running = false;
                     ps_i18n = load_plugin_i18n dir;
                   } in
                   Hashtbl.replace plugins id st;
                   plugin_order := !plugin_order @ [id]
                 end else begin
                   let st = {
                     ps_id = m.m_id; ps_dir = dir; ps_manifest = Some m;
                     ps_enabled = true; ps_status = Stopped;
                     ps_contributions = empty_contributions; ps_proc = None;
                     ps_error = None;
                     ps_display_name = None; ps_display_desc = None;
                     ps_consent_ok = false; ps_signer = signer;
                     ps_watch_stamp = dir_stamp;
                   ps_native_running = false;
                     ps_i18n = load_plugin_i18n dir;
                   } in
                   Hashtbl.replace plugins m.m_id st;
                   plugin_order := !plugin_order @ [m.m_id]
                 end)
        | Error msg ->
            let st = {
              ps_id = name; ps_dir = dir; ps_manifest = None;
              ps_enabled = false; ps_status = Failed msg;
              ps_contributions = empty_contributions; ps_proc = None;
              ps_error = Some msg;
              ps_display_name = None; ps_display_desc = None;
              ps_consent_ok = false; ps_signer = None;
                   ps_watch_stamp = dir_stamp;
                   ps_native_running = false;
              ps_i18n = load_plugin_i18n dir;
            } in
            Hashtbl.replace plugins name st;
            plugin_order := !plugin_order @ [name]
      end
    end) dirs

let permissions_signature (perms : string list) : string =
  if perms = [] then ""
  else
    let sorted = List.sort compare perms in
    Sha256.digest_string_hex (String.concat "\n" sorted)

let load_enabled_states ~(get_setting : string -> string option) : unit =
  get_setting_ref := get_setting;
  List.iter (fun id ->
    match Hashtbl.find_opt plugins id with
    | Some st when st.ps_manifest <> None ->
        (match get_setting (setting_key_prefix ^ id) with
         | Some "0" -> st.ps_enabled <- false
         | Some "1" -> st.ps_enabled <- true
         | _ -> ());
        let perms =
          match st.ps_manifest with Some m -> m.m_permissions | None -> []
        in
        let sigv = permissions_signature perms in
        let granted =
          sigv = ""
          || get_setting (setting_key_prefix ^ id ^ ".consent") = Some sigv
        in
        st.ps_consent_ok <- granted;
        if not granted then st.ps_enabled <- false
    | _ -> ()) !plugin_order

let set_host_state ~(language : string) ~(theme : string) : unit =
  host_language_ref := language;
  host_theme_ref := theme

(* ── 进程通信 ── *)

let send_json st (json : Yojson.Basic.t) =
  match st.ps_proc with
  | Some p when not p.ph_stopping ->
      (try
         output_string p.ph_out (Yojson.Basic.to_string json);
         output_char p.ph_out '\n';
         flush p.ph_out
       with exn ->
         st.ps_error <- Some (Printexc.to_string exn))
  | _ -> ()

let send_init st =
  let fields = [
    ("type", `String "init");
    ("api_version", `Int api_version);
    ("host_version", `String !host_version_ref);
    ("language", `String !host_language_ref);
    ("theme", `String !host_theme_ref);
    ("plugin_id", `String st.ps_id);
    ("plugin_dir", `String st.ps_dir);
    ("data_dir", `String (Option.value ~default:"" !data_dir_ref));
    ("i18n", plugin_i18n_assoc st);
  ] in
  send_json st (`Assoc fields)

let replace_all ~(needle : string) ~(repl : string) (s : string) : string =
  let nl = String.length needle in
  if nl = 0 then s
  else begin
    let buf = Buffer.create (String.length s) in
    let sl = String.length s in
    let i = ref 0 in
    while !i < sl do
      if !i + nl <= sl && String.sub s !i nl = needle then begin
        Buffer.add_string buf repl;
        i := !i + nl
      end else begin
        Buffer.add_char buf s.[!i];
        incr i
      end
    done;
    Buffer.contents buf
  end

let read_plugin_output (id : string) (pid : int) (ic : in_channel) : unit =
  let rec loop () =
    match input_line ic with
    | line ->
        let line = String.trim line in
        if line <> "" then enqueue (Line (id, pid, line));
        loop ()
    | exception End_of_file -> ()
    | exception exn ->
        enqueue (Reader_error (id, pid, Printexc.to_string exn))
  in
  (try loop () with _ -> ());
  (try close_in ic with _ -> ());
  enqueue (Eof (id, pid))

let resolve_entry (dir : string) (entrypoint : string) : string =
  if Filename.is_relative entrypoint then
    let cand = Filename.concat dir entrypoint in
    if Sys.file_exists cand then cand else entrypoint
  else entrypoint

let spawn_plugin (st : plugin_state) (m : manifest) : bool =
  try
    let exe = resolve_entry st.ps_dir m.m_entrypoint in
    (match m.m_signature_pk with
     | None -> ()
     | Some _ ->
         (match Plugin_signing.verify_dir st.ps_dir with
          | Plugin_signing.Valid _ -> ()
          | Plugin_signing.Invalid msg ->
              failwith ("plugin signature invalid: " ^ msg)
          | Plugin_signing.Unsigned ->
              failwith "plugin signature missing"));
    (match m.m_sha256 with
     | None -> ()
     | Some expected ->
         if not (Sys.file_exists exe) then
           failwith
             ("sha256 verification failed: entrypoint not found: " ^ exe);
         let actual = Sha256.digest_file_hex exe in
         if actual <> expected then
           failwith
             (Printf.sprintf
                "entrypoint sha256 mismatch: expected %s, got %s"
                expected actual));
    let args =
      List.map (fun a -> replace_all ~needle:"${plugin_dir}" ~repl:st.ps_dir a)
        m.m_args
    in
    let argv = Array.of_list (exe :: args) in
    let plugin_data_dir =
      let base =
        match !data_dir_ref with Some d -> d | None -> "."
      in
      let d =
        Filename.concat (Filename.concat base "plugin-data") st.ps_id
      in
      (try mkdir_p d with _ -> ());
      d
    in
    let env =
      Array.append (Unix.environment ())
        [| "LABB_PLUGIN_ID=" ^ st.ps_id;
           "LABB_PLUGIN_DIR=" ^ st.ps_dir;
           "LABB_PLUGIN_DATA=" ^ plugin_data_dir;
           "LABB_API_VERSION=" ^ string_of_int api_version |]
    in
    let in_r, in_w = Unix.pipe () in
    let out_r, out_w = Unix.pipe () in
    let log_path = Filename.concat st.ps_dir "plugin.log" in
    let log_fd, close_log =
      try
        Unix.openfile log_path [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND] 0o644,
        true
      with _ -> Unix.stderr, false
    in
    let pid =
      try Unix.create_process_env exe argv env in_r out_w log_fd
      with exn ->
        Unix.close in_r; Unix.close in_w;
        Unix.close out_r; Unix.close out_w;
        if close_log then (try Unix.close log_fd with _ -> ());
        raise exn
    in
    Unix.close in_r;
    Unix.close out_w;
    if close_log then (try Unix.close log_fd with _ -> ());
    let oc = Unix.out_channel_of_descr in_w in
    let ic = Unix.in_channel_of_descr out_r in
    (try set_binary_mode_out oc true with _ -> ());
    (try set_binary_mode_in ic true with _ -> ());
    let job = try job_attach_pid pid with _ -> 0L in
    let handle =
      { ph_pid = pid; ph_out = oc; ph_in = ic; ph_stopping = false;
        ph_job = job }
    in
    st.ps_proc <- Some handle;
    st.ps_status <- Running;
    st.ps_error <- None;
    ignore (Thread.create (fun () -> read_plugin_output st.ps_id pid ic) ());
    send_init st;
    true
  with exn ->
    st.ps_proc <- None;
    st.ps_status <- Failed (Printexc.to_string exn);
    st.ps_error <- Some (Printexc.to_string exn);
    false

let start_plugin (st : plugin_state) : unit =
  match st.ps_manifest with
  | None -> ()
  | Some m when m.m_runtime = "ocaml-cmxs" ->
      if not st.ps_native_running && st.ps_enabled && st.ps_consent_ok then begin
        st.ps_status <- Starting;
        let entry = resolve_entry st.ps_dir m.m_entrypoint in
        let checks =
          match m.m_signature_pk with
          | None -> Ok ()
          | Some _ ->
              (match Plugin_signing.verify_dir st.ps_dir with
               | Plugin_signing.Valid _ -> Ok ()
               | Plugin_signing.Invalid msg ->
                   Error ("plugin signature invalid: " ^ msg)
               | Plugin_signing.Unsigned ->
                   Error "plugin signature missing")
        in
        let checks =
          match checks with
          | Error _ as e -> e
          | Ok () ->
              (match m.m_sha256 with
               | None -> Ok ()
               | Some expected ->
                   if not (Sys.file_exists entry) then
                     Error
                       ("sha256 verification failed: entrypoint not found: "
                        ^ entry)
                   else
                     let actual = Sha256.digest_file_hex entry in
                     if actual = expected then Ok ()
                     else
                       Error
                         (Printf.sprintf
                            "entrypoint sha256 mismatch: expected %s, got %s"
                            expected actual))
        in
        (match checks with
         | Error msg ->
             st.ps_native_running <- false;
             st.ps_status <- Failed msg;
             st.ps_error <- Some msg
         | Ok () ->
             (match
                Native_plugins.start ~id:st.ps_id ~dir:st.ps_dir ~entry
              with
              | Ok () ->
                  st.ps_native_running <- true;
                  st.ps_status <- Running;
                  st.ps_error <- None
              | Error msg ->
                  st.ps_native_running <- false;
                  st.ps_status <- Failed msg;
                  st.ps_error <- Some msg));
        (try !refresh_ui_ref () with _ -> ())
      end
  | Some m ->
      if st.ps_proc = None && st.ps_enabled && st.ps_consent_ok then begin
        st.ps_status <- Starting;
        if not (spawn_plugin st m) then
          (try !refresh_ui_ref () with _ -> ())
      end

let process_alive (pid : int) : bool =
  try
    match Unix.waitpid [Unix.WNOHANG] pid with
    | (0, _) -> true
    | _ -> false
  with
  | Unix.Unix_error (Unix.ECHILD, _, _) -> false
  | _ -> false

(* 优雅退出宽限期：先发送 shutdown + 关闭 stdin；超过 1 秒仍未退出则强制结束。
   进程结束/强杀后关闭 Windows Job Object，确保插件派生的子进程一并清理。 *)
let watch_and_reap_process (pid : int) (job : int64) : unit =
  ignore (Thread.create (fun () ->
    (try
       let deadline = Unix.gettimeofday () +. 1.0 in
       let rec loop () =
         if process_alive pid then begin
           if Unix.gettimeofday () < deadline then begin
             Unix.sleepf 0.05;
             loop ()
           end else begin
             (try Unix.kill pid Sys.sigkill with _ -> ());
             (try ignore (Unix.waitpid [] pid) with _ -> ())
           end
         end
       in
       loop ()
     with _ -> ());
    if job <> 0L then
      (try job_close job with _ -> ())) ())

let stop_plugin (st : plugin_state) : unit =
  let stopped_proc =
    match st.ps_proc with
    | None -> false
    | Some p ->
        p.ph_stopping <- true;
        (try
           output_string p.ph_out (Yojson.Basic.to_string
             (`Assoc [("type", `String "shutdown")]));
           output_char p.ph_out '\n';
           flush p.ph_out
         with _ -> ());
        (try close_out p.ph_out with _ -> ());
        watch_and_reap_process p.ph_pid p.ph_job;
        st.ps_proc <- None;
        true
  in
  let stopped_native =
    if st.ps_native_running then begin
      Native_plugins.stop st.ps_id;
      st.ps_native_running <- false;
      true
    end else false
  in
  if stopped_proc || stopped_native then begin
    st.ps_status <- Stopped;
    st.ps_contributions <- empty_contributions
  end

let start_enabled_plugins () : unit =
  gui_ready_ref := true;
  List.iter (fun id ->
    match Hashtbl.find_opt plugins id with
    | Some st -> start_plugin st
    | None -> ()) !plugin_order

let shutdown () : unit =
  gui_ready_ref := false;
  Hashtbl.iter (fun _ st -> stop_plugin st) plugins;
  (try !refresh_ui_ref () with _ -> ())

(* ── 重载与开发热重载 ── *)

let load_validated_manifest (dir : string) :
    (manifest * string option, string) result =
  try
    let json = Yojson.Basic.from_file (Filename.concat dir manifest_filename) in
    match parse_manifest json with
    | Error msg -> Error msg
    | Ok m ->
        (match m.m_signature_pk with
         | None -> Ok (m, None)
         | Some _ ->
             (match Plugin_signing.verify_dir dir with
              | Plugin_signing.Valid pk -> Ok (m, Some pk)
              | Plugin_signing.Invalid msg ->
                  Error ("invalid plugin signature: " ^ msg)
              | Plugin_signing.Unsigned ->
                  Error "invalid plugin signature: missing signature data"))
  with exn ->
    Error ("cannot read manifest.json: " ^ Printexc.to_string exn)

let recompute_consent (st : plugin_state) : unit =
  match st.ps_manifest with
  | None -> st.ps_consent_ok <- false
  | Some m ->
      let sigv = permissions_signature m.m_permissions in
      let granted =
        sigv = ""
        || !get_setting_ref (setting_key_prefix ^ st.ps_id ^ ".consent")
           = Some sigv
      in
      st.ps_consent_ok <- granted;
      if not granted then st.ps_enabled <- false

(** 重新读取插件 manifest/i18n/签名并重启进程（禁用状态保持禁用） *)
let reload_plugin (id : string) : bool =
  match Hashtbl.find_opt plugins id with
  | None -> false
  | Some st ->
      stop_plugin st;
      st.ps_proc <- None;
      st.ps_contributions <- empty_contributions;
      st.ps_display_name <- None;
      st.ps_display_desc <- None;
      st.ps_status <- Stopped;
      st.ps_error <- None;
      st.ps_signer <- None;
      st.ps_i18n <- load_plugin_i18n st.ps_dir;
      let stamp = plugin_dir_stamp st.ps_dir in
      st.ps_watch_stamp <- stamp;
      (match load_validated_manifest st.ps_dir with
       | Ok (m, signer) when m.m_id = st.ps_id ->
           st.ps_manifest <- Some m;
           st.ps_signer <- signer;
           recompute_consent st;
           if !gui_ready_ref && st.ps_enabled && st.ps_consent_ok then
             start_plugin st
       | Ok (m, _) ->
           st.ps_manifest <- None;
           st.ps_enabled <- false;
           st.ps_status <- Failed ("manifest id changed: " ^ m.m_id);
           st.ps_error <- Some ("manifest id changed: " ^ m.m_id)
       | Error msg ->
           st.ps_manifest <- None;
           st.ps_enabled <- false;
           st.ps_status <- Failed msg;
           st.ps_error <- Some msg);
      (match st.ps_status with
       | Failed msg ->
           Printf.eprintf "[Plugins] reload failed (%s): %s\n%!" id msg
       | _ -> ());
      (try !refresh_ui_ref () with _ -> ());
      true

let dev_watch_enabled () : bool =
  Sys.getenv_opt "LABB_PLUGIN_DEV_WATCH" = Some "1"
  || !get_setting_ref "plugin.dev_watch" = Some "1"

let dev_watch_tick : int ref = ref 0

let check_dev_watch () : unit =
  if dev_watch_enabled () && !gui_ready_ref then begin
    List.iter (fun id ->
      match Hashtbl.find_opt plugins id with
      | Some st when st.ps_manifest <> None ->
          let stamp = plugin_dir_stamp st.ps_dir in
          if stamp > st.ps_watch_stamp +. 0.001 then begin
            Printf.eprintf "[Plugins] file change detected, reloading: %s\n%!"
              id;
            ignore (reload_plugin id)
          end
      | _ -> ()) !plugin_order
  end

(* ── 消息处理 ── *)

let handle_plugin_line (st : plugin_state) (line : string) : unit =
  match
    (try Some (Yojson.Basic.from_string line) with _ -> None)
  with
  | None ->
      st.ps_error <- Some "invalid JSON message from plugin"
  | Some (`Assoc fields) ->
      (match List.assoc_opt "type" fields with
       | Some (`String "register") ->
           let perms =
             match st.ps_manifest with
             | Some m -> m.m_permissions
             | None -> []
           in
           let contribs =
             parse_contributions (`Assoc fields)
             |> filter_contributions perms
           in
           st.ps_contributions <- contribs;
           (match List.assoc_opt "name" fields with
            | Some (`String s) when String.trim s <> "" ->
                st.ps_display_name <- Some (String.trim s)
            | _ -> ());
           (match List.assoc_opt "description" fields with
            | Some (`String s) when String.trim s <> "" ->
                st.ps_display_desc <- Some (String.trim s)
            | _ -> ());
           (try !refresh_ui_ref () with _ -> ())
       | Some (`String ("commands" | "response")) ->
           let raw_commands =
             match List.assoc_opt "commands" fields with
             | Some (`List xs) -> xs
             | _ -> []
           in
           let allowed cmd =
             match cmd with
             | `Assoc f ->
                 (match List.assoc_opt "cmd" f with
                  | Some (`String name) ->
                      plugin_allows_command st.ps_id name
                  | _ -> false)
             | _ -> false
           in
           let commands = List.filter allowed raw_commands in
           if commands <> [] then
             (try !execute_commands_ref st.ps_id commands
              with exn ->
                Printf.eprintf "[Plugins] command error: %s\n%!"
                  (Printexc.to_string exn))
       | _ -> ())
  | Some _ -> ()

let handle_eof (id : string) (pid : int) : unit =
  match Hashtbl.find_opt plugins id with
  | None -> ()
  | Some st ->
      (match st.ps_proc with
       | Some p when p.ph_pid = pid && not p.ph_stopping ->
           st.ps_proc <- None;
           st.ps_status <- Failed "plugin process exited";
           st.ps_error <- Some "Plugin process exited unexpectedly";
           st.ps_contributions <- empty_contributions;
           (try !refresh_ui_ref () with _ -> ())
       | Some p when p.ph_pid = pid ->
           st.ps_proc <- None;
           st.ps_status <- Stopped
       | _ -> ())

let poll_once () : unit =
  incr dev_watch_tick;
  if !dev_watch_tick mod 15 = 0 then
    (try check_dev_watch () with _ -> ());
  let msgs = drain_incoming () in
  List.iter (function
    | Line (id, pid, line) ->
        (match Hashtbl.find_opt plugins id with
         | Some st ->
             (match st.ps_proc with
              | Some p when p.ph_pid = pid -> handle_plugin_line st line
              | _ -> ())
         | None -> ())
    | Reader_error (id, pid, msg) ->
        (match Hashtbl.find_opt plugins id with
         | Some st ->
             (match st.ps_proc with
              | Some p when p.ph_pid = pid ->
                  st.ps_error <- Some ("plugin I/O error: " ^ msg)
              | _ -> ())
         | None -> ())
    | Eof (id, pid) -> handle_eof id pid
  ) msgs

let has_running_plugins () : bool =
  Hashtbl.fold (fun _ st acc ->
    acc || st.ps_proc <> None || st.ps_native_running) plugins false

(* ── 宿主 -> 插件事件 ── *)

let send_event_where (pred : plugin_state -> bool) (name : string)
    (fields : (string * Yojson.Basic.t) list) : unit =
  let base = [("type", `String "event"); ("name", `String name)] in
  let json = `Assoc (base @ fields) in
  Hashtbl.iter (fun _ st ->
    if st.ps_manifest <> None && st.ps_enabled && pred st then
      send_json st json
  ) plugins

let send_event (name : string) (fields : (string * Yojson.Basic.t) list) : unit =
  send_event_where (fun _ -> true) name fields

(** 仅向指定插件发送事件（例如弹窗按钮回调，避免广播给其他插件） *)
let send_event_to (plugin_id : string) (name : string)
    (fields : (string * Yojson.Basic.t) list) : unit =
  match Hashtbl.find_opt plugins plugin_id with
  | Some st when st.ps_manifest <> None && st.ps_enabled ->
      let base = [("type", `String "event"); ("name", `String name)] in
      send_json st (`Assoc (base @ fields))
  | _ -> ()

let dispatch_book_open ~(id : string) ~(title : string) ~(author : string)
    ~(file_path : string) ~(total_pages : int) : unit =
  send_event_where (fun st -> state_has_permission st "reader.books")
    "book_open" [
    ("book_id", `String id);
    ("title", `String title);
    ("author", `String author);
    ("file_path", `String file_path);
    ("total_pages", `Int total_pages);
  ]

let dispatch_book_close () : unit =
  send_event_where (fun st -> state_has_permission st "reader.books")
    "book_close" []

let dispatch_page_change ~(page : int) ~(total_pages : int) : unit =
  send_event_where (fun st -> state_has_permission st "reader.books")
    "page_change" [
    ("page", `Int page);
    ("total_pages", `Int total_pages);
  ]

let dispatch_theme_change ~(theme : string) : unit =
  host_theme_ref := theme;
  send_event "theme_change" [("theme", `String theme)]

let dispatch_language_change ~(language : string) : unit =
  host_language_ref := language;
  let base = [
    ("type", `String "event");
    ("name", `String "language_change");
    ("language", `String language);
  ] in
  Hashtbl.iter (fun _ st ->
    if st.ps_manifest <> None && st.ps_enabled then
      send_json st (`Assoc (base @ [("i18n", plugin_i18n_assoc st)]))
  ) plugins

let dispatch_selection_change ~(text : string)
    ~(range : (int * int * int) option) : unit =
  let fields = [
    ("text", `String text);
    ("range", match range with
      | Some (ch, s, e) -> `List [`Int ch; `Int s; `Int e]
      | None -> `Null);
  ] in
  send_event_where (fun st -> state_has_permission st "reader.selection")
    "selection_change" fields

let invoke (id : string) (action_id : string) (context : Yojson.Basic.t) : unit =
  match Hashtbl.find_opt plugins id with
  | Some st when st.ps_manifest <> None && st.ps_enabled ->
      send_json st (`Assoc [
        ("type", `String "invoke");
        ("id", `String action_id);
        ("plugin_id", `String id);
        ("context", context);
      ])
  | _ -> ()

(* ── 查询与管理 API ── *)

let active_contributions () : (string * contributions) list =
  List.filter_map (fun id ->
    match Hashtbl.find_opt plugins id with
    | Some st when st.ps_manifest <> None && st.ps_enabled
                   && st.ps_proc <> None ->
        Some (id, st.ps_contributions)
    | _ -> None) !plugin_order

let list_plugins () : plugin_summary list =
  List.filter_map (fun id ->
    match Hashtbl.find_opt plugins id with
    | None -> None
    | Some st ->
        let valid, name, version, desc, author, perms, runtime =
          match st.ps_manifest with
          | Some m ->
              true, m.m_name, m.m_version, m.m_description, m.m_author,
              m.m_permissions, m.m_runtime
          | None -> false, st.ps_id, "", "", "", [], ""
        in
        let name = Option.value ~default:name st.ps_display_name in
        let desc = Option.value ~default:desc st.ps_display_desc in
        let error =
          match st.ps_status with
          | Failed msg -> Some msg
          | _ -> st.ps_error
        in
        Some {
          s_id = st.ps_id;
          s_name = name;
          s_version = version;
          s_description = desc;
          s_author = author;
          s_enabled = st.ps_enabled;
          s_running = st.ps_proc <> None || st.ps_native_running;
          s_error = error;
          s_dir = st.ps_dir;
          s_valid = valid;
          s_permissions = perms;
          s_consent_ok = st.ps_consent_ok;
          s_signed = st.ps_signer <> None;
          s_signer = st.ps_signer;
          s_runtime = runtime;
        }) !plugin_order

let grant_permissions ~(save_setting : string -> string -> unit)
    (id : string) : bool =
  match Hashtbl.find_opt plugins id with
  | Some st when st.ps_manifest <> None ->
      let perms =
        match st.ps_manifest with Some m -> m.m_permissions | None -> []
      in
      let sigv = permissions_signature perms in
      st.ps_consent_ok <- true;
      if sigv <> "" then
        (try save_setting (setting_key_prefix ^ id ^ ".consent") sigv
         with _ -> ());
      true
  | _ -> false

let set_enabled_persistent ~(save_setting : string -> string -> unit)
    (id : string) (flag : bool) : unit =
  match Hashtbl.find_opt plugins id with
  | Some st when st.ps_manifest <> None ->
      let perms =
        match st.ps_manifest with Some m -> m.m_permissions | None -> []
      in
      if flag && perms <> [] && not st.ps_consent_ok then begin
        st.ps_enabled <- false;
        (try !refresh_ui_ref () with _ -> ())
      end else begin
        st.ps_enabled <- flag;
        (try save_setting (setting_key_prefix ^ id) (if flag then "1" else "0")
         with _ -> ());
        if flag then begin
          if !gui_ready_ref then start_plugin st
        end else
          stop_plugin st;
        (try !refresh_ui_ref () with _ -> ())
      end
  | _ -> ()

let uninstall (id : string) : bool =
  match Hashtbl.find_opt plugins id with
  | None -> false
  | Some st ->
      stop_plugin st;
      let root = plugin_root () in
      let dir = st.ps_dir in
      let root_norm = Path_utils.normalize_path root in
      let dir_norm = Path_utils.normalize_path dir in
      let root_prefix = Filename.concat root_norm "" in
      let safe =
        String.length dir_norm > String.length root_norm
        && (let plen = String.length root_prefix in
            String.length dir_norm >= plen
            && String.sub dir_norm 0 plen = root_prefix)
      in
      let rec try_remove attempts =
        if remove_dir_rec dir then true
        else if attempts > 0 then begin
          (* Windows 上子进程退出/释放 plugin.log 需要极短时间 *)
          Unix.sleepf 0.05;
          try_remove (attempts - 1)
        end else false
      in
      let ok = safe && try_remove 20 in
      if ok then begin
        Native_plugins.forget id;
        Hashtbl.remove plugins id;
        plugin_order := List.filter (fun x -> x <> id) !plugin_order;
        (try !refresh_ui_ref () with _ -> ())
      end;
      ok

let rec remove_dir_retry (dir : string) (attempts : int) : bool =
  if remove_dir_rec dir then true
  else if attempts > 0 then begin
    (* Windows 上子进程退出/释放 plugin.log 需要极短时间 *)
    Unix.sleepf 0.05;
    remove_dir_retry dir (attempts - 1)
  end else false

let extract_plugin_zip (zip_path : string) (dest : string) :
    (unit, string) result =
  try
    let z = Zip.open_in zip_path in
    Fun.protect ~finally:(fun () -> (try Zip.close_in z with _ -> ())) (fun () ->
      let err = ref None in
      List.iter (fun (e : Zip.entry) ->
        if !err = None then begin
          let name =
            String.map (fun c -> if c = '\\' then '/' else c) e.Zip.filename
          in
          let parts = String.split_on_char '/' name in
          let has_drive_colon =
            String.length name >= 2 && name.[1] = ':'
          in
          let bad =
            name = "" || name.[0] = '/' || has_drive_colon
            || List.exists (fun seg -> seg = ".." || seg = ".") parts
          in
          if bad then
            err := Some ("unsafe path in plugin zip: " ^ e.Zip.filename)
          else if not e.Zip.is_directory then begin
            let rel_parts = List.filter (fun s -> s <> "") parts in
            if rel_parts <> [] then begin
              let target =
                List.fold_left Filename.concat dest rel_parts
              in
              mkdir_p (Filename.dirname target);
              let data = Zip.read_entry z e in
              if String.length data > 50 * 1024 * 1024 then
                err := Some ("plugin file too large: " ^ name)
              else
                write_file target data
            end
          end
        end) (Zip.entries z);
      match !err with
      | Some msg -> Error msg
      | None -> Ok ())
  with exn -> Error ("cannot extract plugin zip: " ^ Printexc.to_string exn)

(** 重新扫描插件目录并保留已有插件的启用状态；GUI 就绪时重启动启用中的插件 *)
let rescan_plugins () : unit =
  Hashtbl.iter (fun _ st -> stop_plugin st) plugins;
  match !data_dir_ref with
  | None -> ()
  | Some data_dir ->
      let hv = !host_version_ref in
      let get_setting = !get_setting_ref in
      scan_plugins ~data_dir ~host_version:hv;
      load_enabled_states ~get_setting;
      if !gui_ready_ref then start_enabled_plugins ();
      (try !refresh_ui_ref () with _ -> ())

(** 从 zip 安装外部插件包：安全解压 → 校验 manifest/sha256 → 移动至 plugins/<id> → 重新扫描 *)
let install_zip (zip_path : string) : (string * string, string) result =
  let root = plugin_root () in
  let temp =
    Filename.concat root
      (Printf.sprintf ".__install_%d_%d" (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1000.0)))
  in
  try
    mkdir_p root;
    if Sys.file_exists temp then ignore (remove_dir_rec temp);
    Unix.mkdir temp 0o755;
    match extract_plugin_zip zip_path temp with
    | Error msg ->
        ignore (remove_dir_rec temp);
        Error msg
    | Ok () ->
        let manifest_path = Filename.concat temp manifest_filename in
        if not (Sys.file_exists manifest_path) then begin
          ignore (remove_dir_rec temp);
          Error "manifest.json not found in plugin package"
        end else begin
          let parsed =
            try
              parse_manifest (Yojson.Basic.from_file manifest_path)
            with exn ->
              Error ("cannot parse manifest.json: " ^ Printexc.to_string exn)
          in
          match parsed with
          | Error msg ->
              ignore (remove_dir_rec temp);
              Error msg
          | Ok m ->
              let hash_check =
                match m.m_sha256 with
                | None -> Ok ()
                | Some expected ->
                    let ep = resolve_entry temp m.m_entrypoint in
                    if not (Sys.file_exists ep) then
                      Error ("cannot verify sha256: entrypoint not found: " ^ ep)
                    else
                      let actual = Sha256.digest_file_hex ep in
                      if actual = expected then Ok ()
                      else
                        Error
                          (Printf.sprintf
                             "entrypoint sha256 mismatch: expected %s, got %s"
                             expected actual)
              in
              let signature_check =
                match m.m_signature_pk with
                | None -> Ok ()
                | Some _ ->
                    (match Plugin_signing.verify_dir temp with
                     | Plugin_signing.Valid _ -> Ok ()
                     | Plugin_signing.Invalid msg ->
                         Error ("invalid plugin signature: " ^ msg)
                     | Plugin_signing.Unsigned ->
                         Error "invalid plugin signature: missing signature data")
              in
              let verify_result =
                match signature_check with
                | Error _ as e -> e
                | Ok () -> hash_check
              in
              match verify_result with
              | Error msg ->
                  ignore (remove_dir_rec temp);
                  Error msg
              | Ok () ->
                  let target = Filename.concat root m.m_id in
                  (match Hashtbl.find_opt plugins m.m_id with
                   | Some st -> stop_plugin st
                   | None -> ());
                  let removed_old =
                    if not (Sys.file_exists target) then true
                    else remove_dir_retry target 20
                  in
                  if not removed_old then begin
                    ignore (remove_dir_rec temp);
                    Error ("cannot remove existing plugin directory: " ^ target)
                  end else begin
                    let moved =
                      try Unix.rename temp target; true
                      with _ -> false
                    in
                    if not moved then begin
                      ignore (remove_dir_rec temp);
                      Error "cannot move installed plugin into plugins directory"
                    end else begin
                      rescan_plugins ();
                      Ok (m.m_id, m.m_name)
                    end
                  end
        end
  with exn ->
      (try ignore (remove_dir_rec temp) with _ -> ());
      Error (Printexc.to_string exn)

let display_name_of (id : string) : string =
  match Hashtbl.find_opt plugins id with
  | Some st ->
      (match st.ps_display_name with
       | Some s -> s
       | None ->
           (match st.ps_manifest with Some m -> m.m_name | None -> id))
  | None -> id

let plugin_dir_of (id : string) : string option =
  match Hashtbl.find_opt plugins id with
  | Some st -> Some st.ps_dir
  | None -> None

let plugin_log_path (id : string) : string option =
  match plugin_dir_of id with
  | Some dir -> Some (Filename.concat dir "plugin.log")
  | None -> None

(** 读取日志文件末尾若干行；文件过大时只读取末尾 max_bytes 字节 *)
let read_log_tail ?(max_lines = 200) ?(max_bytes = 262144) (path : string) :
    string =
  try
    let ic = open_in_bin path in
    Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
      let len = in_channel_length ic in
      let start = max 0 (len - max_bytes) in
      if start > 0 then seek_in ic start;
      let data = really_input_string ic (len - start) in
      let data =
        if start > 0 then
          match String.index_opt data '\n' with
          | Some idx ->
              String.sub data (idx + 1) (String.length data - idx - 1)
          | None -> data
        else data
      in
      let strip_cr line =
        let n = String.length line in
        if n > 0 && line.[n - 1] = '\r' then String.sub line 0 (n - 1)
        else line
      in
      let lines = List.map strip_cr (String.split_on_char '\n' data) in
      let lines =
        match List.rev lines with
        | "" :: rest -> List.rev rest
        | _ -> lines
      in
      let count = List.length lines in
      let tail =
        if count <= max_lines then lines
        else
          let skip = count - max_lines in
          List.filteri (fun i _ -> i >= skip) lines
      in
      String.concat "\n" tail)
  with _ -> ""

(* ── 远程图片缓存 ── *)

let valid_http_url (url : string) : bool =
  let url = String.trim url in
  if String.length url = 0 || String.length url > 2048 then false
  else if not (Http_client.is_http_url url) then false
  else begin
    let ok = ref true in
    String.iter (fun c ->
      let code = Char.code c in
      if code <= 32 || code = 127 then ok := false) url;
    !ok
  end

let image_cache_dir () : string =
  let base =
    match !data_dir_ref with
    | Some d -> d
    | None -> "."
  in
  Filename.concat (Filename.concat base "cache") "plugin_images"

let image_cache_path (url : string) : string =
  let key = Sha256.digest_string_hex (String.trim url) in
  Filename.concat (image_cache_dir ()) (key ^ ".img")

let write_file_atomic (path : string) (content : string) : unit =
  mkdir_p (Filename.dirname path);
  let tmp =
    Printf.sprintf "%s.tmp.%d.%d" path (Unix.getpid ())
      (int_of_float (Unix.gettimeofday () *. 1000.0))
  in
  try
    write_file tmp content;
    (try Unix.rename tmp path
     with _ ->
       (try Sys.remove path with _ -> ());
       Unix.rename tmp path)
  with exn ->
    (try Sys.remove tmp with _ -> ());
    raise exn

let looks_like_image (data : string) : bool =
  let len = String.length data in
  let starts s =
    let sl = String.length s in
    len >= sl && String.sub data 0 sl = s
  in
  (len >= 8 && String.sub data 0 8 = "\137PNG\r\n\026\n")
  || (len >= 3 && String.sub data 0 3 = "\255\216\255")
  || (len >= 6 && (starts "GIF87a" || starts "GIF89a"))
  || (len >= 2 && starts "BM")
  || (len >= 12 && starts "RIFF"
      && String.sub data 8 4 = "WEBP")
  || (let head = String.lowercase_ascii
          (String.sub data 0 (min 256 len)) in
      let contains sub =
        let sl = String.length sub in
        let rec loop i =
          if i + sl > String.length head then false
          else if String.sub head i sl = sub then true
          else loop (i + 1)
        in
        loop 0
      in
      contains "<svg")

let notify_ui_ref : (unit -> unit) ref = ref (fun () -> ())
let remote_image_mutex = Mutex.create ()
let remote_image_inflight : (string, unit) Hashtbl.t = Hashtbl.create 8
let remote_image_max_bytes = 8 * 1024 * 1024

(** 后台下载远程图片到缓存目录；已缓存或正在下载时直接返回。
    只允许 http/https 且需要插件声明 network 权限（由调用方检查）。 *)
let fetch_remote_image ?(timeout_ms = 15000) (url : string) : unit =
  let url = String.trim url in
  if not (valid_http_url url) then ()
  else
    let dest = image_cache_path url in
    if Sys.file_exists dest then ()
    else begin
      let should_start =
        Mutex.lock remote_image_mutex;
        let already = Hashtbl.mem remote_image_inflight url in
        if not already then Hashtbl.add remote_image_inflight url ();
        Mutex.unlock remote_image_mutex;
        not already
      in
      if should_start then
        ignore (Thread.create (fun () ->
          (try
             match Http_client.fetch ~url ~timeout_ms with
             | Ok data
               when String.length data > 0
                    && String.length data <= remote_image_max_bytes
                    && looks_like_image data ->
                 write_file_atomic dest data;
                 (try !notify_ui_ref () with _ -> ())
             | _ -> ()
           with _ -> ());
          Mutex.lock remote_image_mutex;
          Hashtbl.remove remote_image_inflight url;
          Mutex.unlock remote_image_mutex) ())
    end
