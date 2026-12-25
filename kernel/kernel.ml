open Plugin_intf

(** 已注册的插件记录 *)
type registered_plugin = {
  _info    : (module PLUGIN_INFO);
  plugin  : (module PLUGIN);
  enabled : bool ref;
  core    : bool;  (* true = 核心服务，不作为可启停插件 *)
}

(** 内核状态 *)
type t = {
  ctx      : context;
  plugins  : (string, registered_plugin) Hashtbl.t;
  order    : string list ref;  (* 按注册顺序排列的插件名列表 *)
}

(** 创建内核 *)
let create () : t =
  let eb = Event_bus.create () in
  {
    ctx     = Context.create eb;
    plugins = Hashtbl.create 8;
    order   = ref [];
  }

(** 注册核心服务：参与生命周期/请求分发，但不出现在插件列表、不可禁用、不贡献插件 UI *)
let register_core (k : t) (module P : PLUGIN) : unit =
  let entry = {
    _info   = (module P : PLUGIN_INFO);
    plugin = (module P : PLUGIN);
    enabled = ref true;
    core = true;
  } in
  Hashtbl.replace k.plugins P.name entry;
  k.order := P.name :: !(k.order);
  P.on_load k.ctx

(** 注册可选插件（阶段一：编译时静态注册） *)
let register (k : t) (module P : PLUGIN) : unit =
  let entry = {
    _info   = (module P : PLUGIN_INFO);
    plugin = (module P : PLUGIN);
    enabled = ref true;
    core = false;
  } in
  Hashtbl.replace k.plugins P.name entry;
  k.order := P.name :: !(k.order);
  (* 立即调用 on_load *)
  P.on_load k.ctx

(** 可选插件详情：(name, version, description, name_key, description_key, enabled)，
    不含核心服务 *)
let list_plugins_detailed (k : t) :
    (string * string * string * string option * string option * bool) list =
  List.rev !(k.order)
  |> List.filter_map (fun name ->
       match Hashtbl.find_opt k.plugins name with
       | Some rp when not rp.core ->
           let (module I : PLUGIN_INFO) = rp._info in
           Some (name, I.version, I.description, I.name_key, I.description_key,
                 !(rp.enabled))
       | _ -> None)

(** 可选插件列表：(name, version, description, enabled)，不含核心服务 *)
let list_plugins (k : t) : (string * string * string * bool) list =
  list_plugins_detailed k
  |> List.map (fun (name, version, description, _, _, enabled) ->
       (name, version, description, enabled))

(** 核心服务列表：(name, version, description)，仅供诊断/文档使用 *)
let list_core_services (k : t) : (string * string * string) list =
  List.rev !(k.order)
  |> List.filter_map (fun name ->
       match Hashtbl.find_opt k.plugins name with
       | Some rp when rp.core ->
           let (module I : PLUGIN_INFO) = rp._info in
           Some (name, I.version, I.description)
       | _ -> None)

let is_core (k : t) (name : string) : bool =
  match Hashtbl.find_opt k.plugins name with
  | Some rp -> rp.core
  | None -> false

let is_enabled (k : t) (name : string) : bool =
  match Hashtbl.find_opt k.plugins name with
  | Some rp -> rp.core || !(rp.enabled)
  | None -> false

(** 启用 / 禁用可选插件；核心服务不可禁用；状态变化时调用 on_load / on_unload *)
let set_enabled (k : t) (name : string) (flag : bool) : unit =
  match Hashtbl.find_opt k.plugins name with
  | None -> ()
  | Some rp when rp.core -> ()
  | Some rp ->
      let was = !(rp.enabled) in
      if was <> flag then begin
        rp.enabled := flag;
        let (module P : PLUGIN) = rp.plugin in
        if flag then
          (try P.on_load k.ctx with exn ->
             Printf.eprintf "[Kernel] plugin '%s' on_load raised: %s\n%!"
               name (Printexc.to_string exn))
        else
          (try P.on_unload () with exn ->
             Printf.eprintf "[Kernel] plugin '%s' on_unload raised: %s\n%!"
               name (Printexc.to_string exn))
      end

(** 从设置回调恢复可选插件的启用状态；核心服务忽略。
    状态从启用变为禁用时调用 on_unload，从禁用变为启用时调用 on_load，
    确保格式插件等依赖生命周期注册资源的插件不会残留生效。 *)
let load_enabled_states (k : t) ~(get_setting : string -> string option) : unit =
  List.iter (fun name ->
    match Hashtbl.find_opt k.plugins name with
    | Some rp when not rp.core ->
        (match get_setting ("plugin.kernel." ^ name) with
         | Some "0" when !(rp.enabled) ->
             rp.enabled := false;
             let (module P : PLUGIN) = rp.plugin in
             (try P.on_unload () with exn ->
                Printf.eprintf "[Kernel] plugin '%s' on_unload raised: %s\n%!"
                  name (Printexc.to_string exn))
         | Some "1" when not !(rp.enabled) ->
             rp.enabled := true;
             let (module P : PLUGIN) = rp.plugin in
             (try P.on_load k.ctx with exn ->
                Printf.eprintf "[Kernel] plugin '%s' on_load raised: %s\n%!"
                  name (Printexc.to_string exn))
         | _ -> ())
    | _ -> ()
  ) !(k.order)

(** 持久化启用/禁用可选插件 *)
let set_enabled_persistent (k : t) ~(save_setting : string -> string -> unit)
    (name : string) (flag : bool) : unit =
  match Hashtbl.find_opt k.plugins name with
  | Some rp when not rp.core ->
      set_enabled k name flag;
      (try save_setting ("plugin.kernel." ^ name) (if flag then "1" else "0")
       with _ -> ())
  | _ -> ()

(** 生命周期分发 —— 遍历所有已启用插件，调用对应钩子 *)
let dispatch_to_enabled (k : t) (f : (module PLUGIN) -> unit) : unit =
  List.iter (fun name ->
    match Hashtbl.find_opt k.plugins name with
    | Some rp when rp.core || !(rp.enabled) ->
        let (module P : PLUGIN) = rp.plugin in
        (try f (module P) with exn ->
          Printf.eprintf "[Kernel] plugin '%s' hook raised: %s\n%!"
            name (Printexc.to_string exn))
    | _ -> ()
  ) !(k.order)

(** 翻页 *)
let go_to_page (k : t) (page : page_number) : unit =
  Context.update_page k.ctx page;
  dispatch_to_enabled k (fun (module P) -> P.on_page_change page)

(** 打开书籍 *)
let open_book (k : t) (book : book_handle) : unit =
  Context.update_book k.ctx book;
  dispatch_to_enabled k (fun (module P) -> P.on_book_open book);
  (* 检查是否有插件请求跳转到特定页（如恢复上次阅读进度） *)
  (match Context.take_target_page k.ctx with
   | Some page -> go_to_page k page
   | None -> ())

(** 选中文本 *)
let select_text (k : t) (text : string) (start_off : int) (end_off : int) : unit =
  Context.update_selection k.ctx text start_off end_off;
  dispatch_to_enabled k (fun (module P) ->
    P.on_text_select text start_off end_off)

(** 清除选中 *)
let clear_selection (k : t) : unit =
  Context.clear_selection k.ctx

(** 设置主题（亮色 / 暗色 / 纸色） *)
let set_theme (k : t) (theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ]) : unit =
  Context.set_theme k.ctx theme

(** 切换主题 *)
let toggle_theme (k : t) : unit =
  Context.toggle_theme k.ctx

(** ── UI 组装（供 GUI 层调用）── *)

(** 收集所有插件的侧边栏 widget *)
let collect_sidebar_widgets (k : t) : (string * Bogue.Layout.t) list =
  List.filter_map (fun name ->
    match Hashtbl.find_opt k.plugins name with
    | Some rp when not rp.core && !(rp.enabled) ->
        let (module P : PLUGIN) = rp.plugin in
        (try
           match P.sidebar_widget k.ctx with
           | Some layout -> Some (P.name, layout)
           | None -> None
         with exn ->
           Printf.eprintf "[Kernel] plugin '%s' sidebar_widget raised: %s\n%!"
             name (Printexc.to_string exn);
           None)
    | _ -> None
  ) !(k.order)

(** 收集所有插件的工具栏按钮 *)
let collect_toolbar_buttons (k : t) : (string * (unit -> unit)) list =
  List.concat_map (fun name ->
    match Hashtbl.find_opt k.plugins name with
    | Some rp when not rp.core && !(rp.enabled) ->
        let (module P : PLUGIN) = rp.plugin in
        (try P.toolbar_buttons () with exn ->
          Printf.eprintf "[Kernel] plugin '%s' toolbar_buttons raised: %s\n%!"
            name (Printexc.to_string exn);
          [])
    | _ -> []
  ) !(k.order)

(** 收集所有插件的菜单项 *)
let collect_menu_items (k : t) : (string * (unit -> unit)) list =
  List.concat_map (fun name ->
    match Hashtbl.find_opt k.plugins name with
    | Some rp when not rp.core && !(rp.enabled) ->
        let (module P : PLUGIN) = rp.plugin in
        (try P.menu_items () with exn ->
          Printf.eprintf "[Kernel] plugin '%s' menu_items raised: %s\n%!"
            name (Printexc.to_string exn);
          [])
    | _ -> []
  ) !(k.order)

(** 请求/响应：向指定插件发送请求 *)
let request (k : t) (target_plugin : string) (req : string) : string option =
  match Hashtbl.find_opt k.plugins target_plugin with
  | Some rp when rp.core || !(rp.enabled) ->
      let (module P : PLUGIN) = rp.plugin in
      (try P.handle_request req with exn ->
        Printf.eprintf "[Kernel] plugin '%s' handle_request raised: %s\n%!"
          target_plugin (Printexc.to_string exn);
        None)
  | _ -> None

(** 获取内核上下文（只读访问，供 GUI 层读取状态） *)
let get_ctx (k : t) : context = k.ctx

(** 运行时发布事件（供插件通过 Context 调用） *)
let publish_event (k : t) (topic : string) (payload : string) : unit =
  Event_bus.publish k.ctx.event_bus topic payload

(** 应用退出时的清理 *)
let shutdown (k : t) : unit =
  dispatch_to_enabled k (fun (module P) -> P.on_app_close ());
  dispatch_to_enabled k (fun (module P) -> P.on_unload ())
