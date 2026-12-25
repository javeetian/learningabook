(** 页面缩略图静态功能插件：为固定版式文档（PDF / CBZ / CBR）向 Reader
    请求低分辨率缩略图，并在插件内维护一个小的 LRU 路径缓存。
    GUI 通过 Kernel.request kernel "Thumbnails" 请求：
      "get:<page>:<max_w>:<max_h>"
      "get_theme:<page>:<max_w>:<max_h>:<br>:<bg>:<bb>:<fr>:<fg>:<fb>"
    返回渲染后的图片临时文件路径（失败时返回空串）。 *)

open Plugin_intf

type state = {
  mutable kernel : Kernel.t option;
  mutable cache : (string, string) Hashtbl.t;  (* 请求键 -> 图片临时路径 *)
  mutable order : string list;                 (* LRU 顺序，最近使用在前 *)
}

let st = {
  kernel = None;
  cache = Hashtbl.create 64;
  order = [];
}

let max_cache = 48

let name = "Thumbnails"
let version = "0.1.0"
let description = "Fixed page thumbnail static feature plugin"
let name_key = None
let description_key = Some "plugin.kernel.thumbnails.desc"

(** 注入内核引用 —— 由 main.ml 在注册前调用 *)
let set_kernel (k : Kernel.t) = st.kernel <- Some k

let clear_cache () =
  Hashtbl.clear st.cache;
  st.order <- []

(* ── 生命周期 ── *)

let on_load (_ctx : context) = clear_cache ()

let on_unload () =
  clear_cache ();
  st.kernel <- None

let on_book_open (_book : book_handle) = clear_cache ()

let on_page_change (_page : page_number) = ()

let on_text_select (_text : string) (_start : int) (_end : int) = ()

let on_app_close () = ()

(* ── UI 贡献点：缩略图侧栏由 GUI 主窗口提供 ── *)

let sidebar_widget (_ctx : context) : Bogue.Layout.t option = None

let toolbar_buttons () : (string * (unit -> unit)) list = []

let menu_items () : (string * (unit -> unit)) list = []

(* ── 缩略图路径缓存 ── *)

let touch key =
  st.order <- key :: List.filter (fun k -> k <> key) st.order

let cache_lookup key =
  match Hashtbl.find_opt st.cache key with
  | Some path when path <> "" && Sys.file_exists path ->
      touch key;
      Some path
  | Some _ ->
      Hashtbl.remove st.cache key;
      st.order <- List.filter (fun k -> k <> key) st.order;
      None
  | None -> None

let cache_put key path =
  if path <> "" then begin
    Hashtbl.replace st.cache key path;
    touch key;
    let rec trim keys =
      if List.length keys > max_cache then
        match List.rev keys with
        | oldest :: rest_rev ->
            Hashtbl.remove st.cache oldest;
            trim (List.rev rest_rev)
        | [] -> []
      else keys
    in
    st.order <- trim st.order
  end

let request_reader (req : string) : string =
  match st.kernel with
  | None -> ""
  | Some k ->
      (match Kernel.request k "Reader" req with
       | Some p -> p
       | None -> "")

let cached_lookup key (fetch : unit -> string) : string =
  match cache_lookup key with
  | Some p -> p
  | None ->
      let p = fetch () in
      cache_put key p;
      p

(* ── 插件请求 ── *)

let handle_request (req : string) : string option =
  match String.split_on_char ':' req with
  | ["get"; page; max_w; max_h] ->
      Some (cached_lookup req (fun () ->
        request_reader
          (Printf.sprintf "get_fixed_page_render:%s:%s:%s" page max_w max_h)))
  | ["get_theme"; page; max_w; max_h; br; bg; bb; fr; fg; fb] ->
      Some (cached_lookup req (fun () ->
        request_reader
          (Printf.sprintf
             "get_fixed_page_render_theme:%s:%s:%s:%s:%s:%s:%s:%s:%s"
             page max_w max_h br bg bb fr fg fb)))
  | _ -> None
