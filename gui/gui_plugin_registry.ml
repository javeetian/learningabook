(** GUI 功能插件注册表：注册/启停插件、初始化上下文、派发生命周期事件、
    汇总菜单与工具栏贡献，以及插件间请求转发。 *)

open Gui_plugin_intf

type registered = {
  plugin : (module GUI_PLUGIN);
  enabled : bool ref;
  order : int;
  hidden : bool;  (* 宿主内部桥接插件：参与贡献点但不出现在插件列表 *)
}

type t = {
  mutable plugins : registered list;
  mutable ctx : gui_context option;
  mutable next_order : int;
  mutable started : bool;
}

type resolved_menu_item = {
  rmi_id : string;
  rmi_label : string;
  rmi_section : menu_section;
  rmi_order : int;
  rmi_action : unit -> unit;
}

type resolved_toolbar_item = {
  rti_id : string;
  rti_label : string;
  rti_order : int;
  rti_active : bool;
  rti_action : unit -> unit;
}

type resolved_shortcut_item = {
  rsi_id : string;
  rsi_key : Tsdl.Sdl.keycode;
  rsi_ctrl : bool;
  rsi_shift : bool;
  rsi_plugin : string;
  rsi_action : unit -> unit;
}

let create () = {
  plugins = [];
  ctx = None;
  next_order = 0;
  started = false;
}

(** 全局默认注册表：main.ml 注册内置 GUI 插件，主窗口在构建界面时初始化 *)
let default = create ()

let plugin_name (r : registered) : string =
  let module P = (val r.plugin : GUI_PLUGIN) in
  P.name

let log_error name hook exn =
  Printf.eprintf "[GuiPlugin] %s.%s raised: %s\n%!"
    name hook (Printexc.to_string exn)

let safe name hook f =
  try f () with exn -> log_error name hook exn

let register_entry (t : t) ~(hidden : bool) (module P : GUI_PLUGIN) : unit =
  t.plugins <-
    List.filter (fun r -> plugin_name r <> P.name) t.plugins;
  let entry = {
    plugin = (module P : GUI_PLUGIN);
    enabled = ref true;
    order = t.next_order;
    hidden;
  } in
  t.next_order <- t.next_order + 1;
  t.plugins <- t.plugins @ [entry];
  match t.ctx with
  | Some ctx when t.started ->
      safe P.name "on_gui_load" (fun () -> P.on_gui_load ctx)
  | _ -> ()

let register (t : t) (module P : GUI_PLUGIN) : unit =
  register_entry t ~hidden:false (module P)

(** 注册宿主内部桥接插件：贡献点生效但不显示在插件列表与插件管理中 *)
let register_hidden (t : t) (module P : GUI_PLUGIN) : unit =
  register_entry t ~hidden:true (module P)

let unregister (t : t) (name : string) : unit =
  let found = List.find_opt (fun r -> plugin_name r = name) t.plugins in
  (match found with
   | Some r ->
       if !(r.enabled) then
         (match t.ctx with
          | Some _ ->
              let module P = (val r.plugin : GUI_PLUGIN) in
              safe name "on_gui_unload" P.on_gui_unload
          | None -> ())
   | None -> ());
  t.plugins <- List.filter (fun r -> plugin_name r <> name) t.plugins

let set_enabled (t : t) (name : string) (flag : bool) : unit =
  match List.find_opt (fun r -> plugin_name r = name) t.plugins with
  | None -> ()
  | Some r ->
      let module P = (val r.plugin : GUI_PLUGIN) in
      if P.core && not flag then ()
      else begin
        let was = !(r.enabled) in
        r.enabled := flag;
        if was <> flag then begin
          match flag, t.ctx with
          | true, Some ctx when t.started ->
              safe name "on_gui_load" (fun () -> P.on_gui_load ctx)
          | false, Some _ ->
              safe name "on_gui_unload" P.on_gui_unload
          | _ -> ()
        end
      end

let is_core (t : t) (name : string) : bool =
  match List.find_opt (fun r -> plugin_name r = name) t.plugins with
  | Some r ->
      let module P = (val r.plugin : GUI_PLUGIN) in
      P.core
  | None -> false

(** 从设置回调恢复 GUI 插件启用状态（核心插件忽略） *)
let load_enabled_states (t : t) ~(get_setting : string -> string option) : unit =
  List.iter (fun r ->
    let module P = (val r.plugin : GUI_PLUGIN) in
    if not P.core then
      match get_setting ("plugin.gui." ^ P.name) with
      | Some "0" -> r.enabled := false
      | Some "1" -> r.enabled := true
      | _ -> ()
  ) t.plugins

(** 启用/禁用 GUI 插件并持久化；核心插件不可禁用 *)
let set_enabled_persistent (t : t) ~(save_setting : string -> string -> unit)
    (name : string) (flag : bool) : unit =
  match List.find_opt (fun r -> plugin_name r = name) t.plugins with
  | Some r ->
      let module P = (val r.plugin : GUI_PLUGIN) in
      if not P.core then begin
        set_enabled t name flag;
        (try save_setting ("plugin.gui." ^ P.name) (if flag then "1" else "0")
         with _ -> ())
      end
  | None -> ()

let is_enabled (t : t) (name : string) : bool =
  match List.find_opt (fun r -> plugin_name r = name) t.plugins with
  | Some r -> !(r.enabled)
  | None -> false

(** 已注册插件列表：(name, version, description, enabled) *)
let list_plugins (t : t) : (string * string * string * bool) list =
  t.plugins
  |> List.filter (fun r -> not r.hidden)
  |> List.map (fun r ->
    let module P = (val r.plugin : GUI_PLUGIN) in
    (P.name, P.version, P.description, !(r.enabled))
  )

(** Registered plugin details:
    (name, version, description, name_key, description_key, core, enabled) *)
let list_plugins_detailed (t : t) :
    (string * string * string * string option * string option * bool * bool) list =
  t.plugins
  |> List.filter (fun r -> not r.hidden)
  |> List.map (fun r ->
    let module P = (val r.plugin : GUI_PLUGIN) in
    (P.name, P.version, P.description, P.name_key, P.description_key,
     P.core, !(r.enabled))
  )

let iter_enabled (t : t) (f : (module GUI_PLUGIN) -> gui_context -> unit) : unit =
  match t.ctx with
  | None -> ()
  | Some ctx ->
      List.iter (fun r ->
        if !(r.enabled) then begin
          let module P = (val r.plugin : GUI_PLUGIN) in
          f (module P) ctx
        end
      ) t.plugins

(** 注入主窗口上下文并调用各插件的 on_gui_load（重复调用不重复加载） *)
let init (t : t) (ctx : gui_context) : unit =
  t.ctx <- Some ctx;
  if not t.started then begin
    t.started <- true;
    iter_enabled t (fun (module P : GUI_PLUGIN) ctx ->
      safe P.name "on_gui_load" (fun () -> P.on_gui_load ctx))
  end

(** 关闭应用：依次调用 on_app_close 与 on_gui_unload *)
let shutdown (t : t) : unit =
  if t.started then begin
    iter_enabled t (fun (module P : GUI_PLUGIN) ctx ->
      safe P.name "on_app_close" (fun () -> P.on_app_close ctx));
    iter_enabled t (fun (module P : GUI_PLUGIN) _ctx ->
      safe P.name "on_gui_unload" P.on_gui_unload);
    t.started <- false;
    t.ctx <- None
  end

(* ── 生命周期事件派发 ── *)

(** 事件派发后的通知回调（宿主可据此刷新工具栏 active 状态等） *)
let on_event : (unit -> unit) ref = ref (fun () -> ())

let notify_event () =
  (try !on_event () with _ -> ())

let dispatch_book_open (t : t) (book : Plugin_intf.book_handle) : unit =
  iter_enabled t (fun (module P : GUI_PLUGIN) ctx ->
    safe P.name "on_book_open" (fun () -> P.on_book_open ctx book));
  notify_event ()

let dispatch_book_close (t : t) : unit =
  iter_enabled t (fun (module P : GUI_PLUGIN) ctx ->
    safe P.name "on_book_close" (fun () -> P.on_book_close ctx));
  notify_event ()

let dispatch_page_change (t : t) (page : int) : unit =
  iter_enabled t (fun (module P : GUI_PLUGIN) ctx ->
    safe P.name "on_page_change" (fun () -> P.on_page_change ctx page));
  notify_event ()

let dispatch_theme_change (t : t) (theme : theme_mode) : unit =
  iter_enabled t (fun (module P : GUI_PLUGIN) ctx ->
    safe P.name "on_theme_change" (fun () -> P.on_theme_change ctx theme));
  notify_event ()

let dispatch_language_change (t : t) (lang : Locale.lang) : unit =
  iter_enabled t (fun (module P : GUI_PLUGIN) ctx ->
    safe P.name "on_language_change" (fun () -> P.on_language_change ctx lang));
  notify_event ()

let dispatch_selection (t : t) (text : string) (range : (int * int) option) : unit =
  iter_enabled t (fun (module P : GUI_PLUGIN) ctx ->
    safe P.name "on_selection" (fun () -> P.on_selection ctx text range));
  notify_event ()

(* ── 贡献点解析 ── *)

let resolved_menu_items (t : t) : resolved_menu_item list =
  match t.ctx with
  | None -> []
  | Some ctx ->
      let collected =
        List.concat_map (fun r ->
          if not !(r.enabled) then []
          else begin
            let module P = (val r.plugin : GUI_PLUGIN) in
            try
              P.menu_items ctx
              |> List.filter_map (fun (mi : menu_item) ->
                   let enabled =
                     match mi.mi_enabled with
                     | None -> true
                     | Some f -> (try f ctx with exn -> log_error P.name "mi_enabled" exn; false)
                   in
                   if not enabled then None
                   else
                     Some (r.order, mi.mi_order, mi.mi_id, {
                       rmi_id = mi.mi_id;
                       rmi_label = mi.mi_label;
                       rmi_section = mi.mi_section;
                       rmi_order = mi.mi_order;
                       rmi_action = (fun () ->
                         safe P.name "mi_action" (fun () -> mi.mi_action ctx));
                     }))
            with exn ->
              log_error P.name "menu_items" exn;
              []
          end
        ) t.plugins
      in
      collected
      |> List.sort (fun (o1, i1, id1, _) (o2, i2, id2, _) ->
           let c = compare i1 i2 in
           if c <> 0 then c
           else let c = compare o1 o2 in
                if c <> 0 then c else String.compare id1 id2)
      |> List.map (fun (_, _, _, item) -> item)

let resolved_toolbar_items (t : t) : resolved_toolbar_item list =
  match t.ctx with
  | None -> []
  | Some ctx ->
      let collected =
        List.concat_map (fun r ->
          if not !(r.enabled) then []
          else begin
            let module P = (val r.plugin : GUI_PLUGIN) in
            try
              P.toolbar_items ctx
              |> List.filter_map (fun (ti : toolbar_item) ->
                   let visible =
                     match ti.ti_visible with
                     | None -> true
                     | Some f -> (try f ctx with exn -> log_error P.name "ti_visible" exn; false)
                   in
                   if not visible then None
                   else
                     let active =
                       match ti.ti_active with
                       | None -> false
                       | Some f -> (try f ctx with exn -> log_error P.name "ti_active" exn; false)
                     in
                     Some (r.order, ti.ti_order, ti.ti_id, {
                       rti_id = ti.ti_id;
                       rti_label = ti.ti_label;
                       rti_order = ti.ti_order;
                       rti_active = active;
                       rti_action = (fun () ->
                         safe P.name "ti_action" (fun () -> ti.ti_action ctx));
                     }))
            with exn ->
              log_error P.name "toolbar_items" exn;
              []
          end
        ) t.plugins
      in
      collected
      |> List.sort (fun (o1, i1, id1, _) (o2, i2, id2, _) ->
           let c = compare i1 i2 in
           if c <> 0 then c
           else let c = compare o1 o2 in
                if c <> 0 then c else String.compare id1 id2)
      |> List.map (fun (_, _, _, item) -> item)

(** 收集已启用插件贡献的侧栏布局：[(插件名, 布局)]，异常隔离 *)
let resolved_sidebar_widgets (t : t) : (string * Bogue.Layout.t) list =
  match t.ctx with
  | None -> []
  | Some ctx ->
      List.filter_map (fun r ->
        if not !(r.enabled) then None
        else begin
          let module P = (val r.plugin : GUI_PLUGIN) in
          try
            match P.sidebar_widget ctx with
            | Some layout -> Some (P.name, layout)
            | None -> None
          with exn ->
            log_error P.name "sidebar_widget" exn;
            None
        end
      ) t.plugins

type resolved_right_sidebar_tab = {
  rrst_plugin : string;
  rrst_id : string;
  rrst_title : string;
  rrst_build : unit -> Bogue.Layout.t;
}

(** 收集所有已启用插件的右侧栏页签提供者 *)
let resolved_right_sidebar_tabs (t : t) : resolved_right_sidebar_tab list =
  match t.ctx with
  | None -> []
  | Some ctx ->
      List.concat_map (fun r ->
        if not !(r.enabled) then []
        else begin
          let module P = (val r.plugin : GUI_PLUGIN) in
          try
            P.right_sidebar_tabs ctx
            |> List.map (fun (tab : right_sidebar_tab) ->
                 {
                   rrst_plugin = P.name;
                   rrst_id = P.name ^ ":" ^ tab.rst_id;
                   rrst_title = tab.rst_title;
                   rrst_build = tab.rst_build;
                 })
          with exn ->
            log_error P.name "right_sidebar_tabs" exn;
            []
        end
      ) t.plugins

(** 收集所有插件声明的快捷键（包含当前禁用的插件：动态启用后无需重建快捷键表，
    调用时再检查插件启用状态与 visible/enabled 条件） *)
let resolved_shortcuts (t : t) : resolved_shortcut_item list =
  match t.ctx with
  | None -> []
  | Some ctx ->
      List.concat_map (fun r ->
        let module P = (val r.plugin : GUI_PLUGIN) in
        try
          P.shortcuts ctx
          |> List.map (fun (si : shortcut_item) ->
               {
                 rsi_id = P.name ^ ":" ^ si.si_id;
                 rsi_key = si.si_key;
                 rsi_ctrl = si.si_ctrl;
                 rsi_shift = si.si_shift;
                 rsi_plugin = P.name;
                 rsi_action = (fun () ->
                   if not (is_enabled t P.name) then ()
                   else
                     let visible =
                       match si.si_visible with
                       | None -> true
                       | Some f ->
                           (try f ctx with exn ->
                              log_error P.name "si_visible" exn; false)
                     in
                     let enabled =
                       match si.si_enabled with
                       | None -> true
                       | Some f ->
                           (try f ctx with exn ->
                              log_error P.name "si_enabled" exn; false)
                     in
                     if visible && enabled then
                       safe P.name "si_action" (fun () -> si.si_action ctx));
               })
        with exn ->
          log_error P.name "shortcuts" exn;
          []
      ) t.plugins

(** 收集已启用插件贡献的阅读区右键菜单自定义片段，按槽位排序 *)
let resolved_selection_menu_sections (t : t)
    (sel : selection_menu_context) : (int * Bogue.Layout.t) list =
  match t.ctx with
  | None -> []
  | Some ctx ->
      let collected =
        List.concat_map (fun r ->
          if not !(r.enabled) then []
          else begin
            let module P = (val r.plugin : GUI_PLUGIN) in
            try
              P.selection_menu_sections ctx sel
              |> List.map (fun (order, layout) -> (order, r.order, layout))
            with exn ->
              log_error P.name "selection_menu_sections" exn;
              []
          end
        ) t.plugins
      in
      collected
      |> List.sort (fun (o1, p1, _) (o2, p2, _) ->
           let c = compare o1 o2 in
           if c <> 0 then c else compare p1 p2)
      |> List.map (fun (order, _, layout) -> (order, layout))

type resolved_selection_menu_item = {
  rsmi_id : string;
  rsmi_order : int;
  rsmi_label : string;
  rsmi_action : unit -> unit;
}

(** 收集已启用插件的声明式右键菜单项，按槽位排序 *)
let resolved_selection_menu_items (t : t)
    (sel : selection_menu_context) : resolved_selection_menu_item list =
  match t.ctx with
  | None -> []
  | Some ctx ->
      let collected =
        List.concat_map (fun r ->
          if not !(r.enabled) then []
          else begin
            let module P = (val r.plugin : GUI_PLUGIN) in
            try
              P.selection_menu_items ctx sel
              |> List.filter_map (fun (it : selection_menu_item) ->
                   let visible =
                     match it.smi_visible with
                     | None -> true
                     | Some f ->
                         (try f ctx sel with exn ->
                            log_error P.name "smi_visible" exn; false)
                   in
                   let enabled =
                     match it.smi_enabled with
                     | None -> true
                     | Some f ->
                         (try f ctx sel with exn ->
                            log_error P.name "smi_enabled" exn; false)
                   in
                   if not (visible && enabled) then None
                   else
                     let label =
                       try it.smi_label ctx sel with exn ->
                         log_error P.name "smi_label" exn; it.smi_id
                     in
                     Some (r.order, it.smi_order, P.name ^ ":" ^ it.smi_id, {
                       rsmi_id = P.name ^ ":" ^ it.smi_id;
                       rsmi_order = it.smi_order;
                       rsmi_label = label;
                       rsmi_action = (fun () ->
                         if not (is_enabled t P.name) then ()
                         else
                           safe P.name "smi_action" (fun () ->
                             it.smi_action ctx sel));
                     }))
            with exn ->
              log_error P.name "selection_menu_items" exn;
              []
          end
        ) t.plugins
      in
      collected
      |> List.sort (fun (o1, p1, id1, _) (o2, p2, id2, _) ->
           let c = compare o1 o2 in
           if c <> 0 then c
           else let c = compare p1 p2 in
                if c <> 0 then c else String.compare id1 id2)
      |> List.map (fun (_, _, _, item) -> item)

(** 插件间请求：按注册顺序转发，第一个返回 [Some _] 的结果生效 *)
let request (t : t) (req : string) : string option =
  match t.ctx with
  | None -> None
  | Some ctx ->
      let rec loop = function
        | [] -> None
        | r :: rest ->
            if not !(r.enabled) then loop rest
            else begin
              let module P = (val r.plugin : GUI_PLUGIN) in
              match
                (try P.handle_request ctx req with exn ->
                   log_error P.name "handle_request" exn; None)
              with
              | Some _ as result -> result
              | None -> loop rest
            end
      in
      loop t.plugins
