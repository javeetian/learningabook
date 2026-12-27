(** 原生 OCaml .cmxs 插件加载与注册表：
    - 通过 Dynlink 在宿主进程内加载受信任 .cmxs；
    - 插件顶层调用 [Plugin_sdk.register] 注册贡献回调；
    - 模块名已加载后无法卸载（OCaml Dynlink 限制）：禁用仅注销贡献/调用 on_unload，
      重新启用复用已加载模块；文件更新后需重启应用。 *)

type loaded = {
  l_id : string;
  l_dir : string;
  l_entry : string;
  l_mtime : float;
  l_size : int;
  l_plugin : Plugin_sdk.plugin;
  mutable l_active : bool;
}

let loaded_tbl : (string, loaded) Hashtbl.t = Hashtbl.create 4
let loaded_order : string list ref = ref []
let loading_id : string option ref = ref None
let registered_tmp : Plugin_sdk.plugin option ref = ref None

(** 由 GUI 桥接模块设置的激活/停用回调（用于 on_load 与清理 UI 状态） *)
let plugin_activated_ref : (string -> Plugin_sdk.plugin -> unit) ref =
  ref (fun _ _ -> ())
let plugin_deactivated_ref : (string -> Plugin_sdk.plugin -> unit) ref =
  ref (fun _ _ -> ())

let () =
  Plugin_sdk.register_hook := (fun plugin ->
    match !loading_id with
    | None ->
        Printf.eprintf
          "[NativePlugins] Plugin_sdk.register called outside plugin load\n%!"
    | Some _ ->
        (match !registered_tmp with
         | None -> registered_tmp := Some plugin
         | Some _ ->
             Printf.eprintf
               "[NativePlugins] duplicate Plugin_sdk.register ignored\n%!"))

let file_stamp (path : string) : float * int =
  try
    let st = Unix.stat path in
    (st.Unix.st_mtime, st.Unix.st_size)
  with _ -> (0.0, 0)

let start ~(id : string) ~(dir : string) ~(entry : string) :
    (unit, string) result =
  (match Hashtbl.find_opt loaded_tbl id with
   | Some l ->
       let mtime, size = file_stamp l.l_entry in
       if mtime <> l.l_mtime || size <> l.l_size then
         Error
           "native plugin module already loaded; restart the app to load the updated .cmxs"
       else begin
         if not l.l_active then begin
           l.l_active <- true;
           (try !plugin_activated_ref id l.l_plugin with _ -> ())
         end;
         Ok ()
       end
   | None ->
       if not (Sys.file_exists entry) then
         Error ("native plugin entrypoint not found: " ^ entry)
       else begin
         let mtime, size = file_stamp entry in
         registered_tmp := None;
         loading_id := Some id;
         let load_res =
           try
             Dynlink.loadfile entry;
             Ok ()
           with
           | Dynlink.Error err ->
               Error ("Dynlink error: " ^ Dynlink.error_message err)
           | exn -> Error (Printexc.to_string exn)
         in
         loading_id := None;
         match load_res with
         | Error msg -> Error msg
         | Ok () ->
             (match !registered_tmp with
              | None ->
                  Error "native plugin did not call Plugin_sdk.register"
              | Some plugin ->
                  let l = {
                    l_id = id;
                    l_dir = dir;
                    l_entry = entry;
                    l_mtime = mtime;
                    l_size = size;
                    l_plugin = plugin;
                    l_active = true;
                  } in
                  Hashtbl.replace loaded_tbl id l;
                  loaded_order := !loaded_order @ [id];
                  (try !plugin_activated_ref id plugin with _ -> ());
                  Ok ())
       end)

let stop (id : string) : unit =
  match Hashtbl.find_opt loaded_tbl id with
  | Some l when l.l_active ->
      l.l_active <- false;
      (match l.l_plugin.Plugin_sdk.on_unload with
       | Some f ->
           (try f ()
            with exn ->
              Printf.eprintf "[NativePlugins] on_unload error (%s): %s\n%!"
                id (Printexc.to_string exn))
       | None -> ());
      (try !plugin_deactivated_ref id l.l_plugin with _ -> ())
  | _ -> ()

let active_plugins () : (string * Plugin_sdk.plugin) list =
  List.filter_map (fun id ->
    match Hashtbl.find_opt loaded_tbl id with
    | Some l when l.l_active -> Some (id, l.l_plugin)
    | _ -> None) !loaded_order

let loaded_plugins () : (string * Plugin_sdk.plugin) list =
  List.filter_map (fun id ->
    match Hashtbl.find_opt loaded_tbl id with
    | Some l -> Some (id, l.l_plugin)
    | None -> None) !loaded_order

let is_loaded (id : string) : bool = Hashtbl.mem loaded_tbl id

let is_active (id : string) : bool =
  match Hashtbl.find_opt loaded_tbl id with
  | Some l -> l.l_active
  | None -> false

(** 卸载插件目录后从注册表移除（已加载模块代码仍留在进程内，无法真正卸载） *)
let forget (id : string) : unit =
  (match Hashtbl.find_opt loaded_tbl id with
   | Some l when l.l_active ->
       l.l_active <- false;
       (try !plugin_deactivated_ref id l.l_plugin with _ -> ())
   | _ -> ());
  Hashtbl.remove loaded_tbl id;
  loaded_order := List.filter (fun x -> x <> id) !loaded_order
