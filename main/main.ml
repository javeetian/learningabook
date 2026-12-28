(** 递归创建目录（跨平台，替代 Sys.command "mkdir -p"） *)
let _ = Preload.touch ()  (* 强制链接 Preload 模块，确保 DLL 在 tsdl 之前加载 *)

let rec mkdir_p dir =
  if Sys.file_exists dir then
    if Sys.is_directory dir then () else failwith (dir ^ " exists but is not a directory")
  else begin
    mkdir_p (Filename.dirname dir);
    Unix.mkdir dir 0o755
  end

(** 可执行文件所在目录。
    MSIX/安装版里 assets 与 exe 同目录；从开始菜单启动时当前工作目录
    不一定是安装目录，所以资源查找必须先看 exe 所在目录。 *)
let exe_dir () =
  try Filename.dirname Sys.executable_name
  with _ ->
    (try Filename.dirname Sys.argv.(0) with _ -> ".")

(** 从 [dir] 开始逐级向上查找 assets/<name> 目录 *)
let rec find_asset_up (dir : string) (name : string) : string option =
  let candidate = Filename.concat dir (Filename.concat "assets" name) in
  if Sys.file_exists candidate && Sys.is_directory candidate then Some candidate
  else
    let parent = Filename.dirname dir in
    if parent = dir || parent = "" then None
    else find_asset_up parent name

(** 查找 assets/<name> 目录：
    1. exe 同目录（打包安装版）
    2. 从 exe 向上查找（开发版：exe 在 _build/default/main，仓库根有 assets）
    3. 当前工作目录（开发版从仓库根运行） *)
let find_asset_dir (name : string) : string option =
  match find_asset_up (exe_dir ()) name with
  | Some _ as r -> r
  | None ->
      let rel = Filename.concat "assets" name in
      if Sys.file_exists rel && Sys.is_directory rel then Some rel else None

(** 获取数据目录路径（跨平台）（与 engine.ml 的 get_data_dir 保持一致））
    优先级：EBOOK_READER_DATA > 已有旧数据目录 > Windows LOCALAPPDATA >
    ~/.local/share（macOS/Linux）。旧数据目录存在 data.db 时继续沿用，
    避免升级/安装 MSIX 后找不到已有书籍和笔记。 *)
let get_data_dir () =
  match Sys.getenv_opt "EBOOK_READER_DATA" with
  | Some p -> p
  | None ->
      let home =
        match Sys.getenv_opt "USERPROFILE" with
        | Some p -> p
        | None ->
            (try Sys.getenv "HOME" with Not_found ->
             try Sys.getenv "HOMEPATH" with Not_found -> ".")
      in
      let legacy = Filename.concat home ".local/share/learningabook" in
      if Sys.file_exists legacy && Sys.file_exists (Filename.concat legacy "data.db")
      then legacy
      else if Sys.win32 then
        (match Sys.getenv_opt "LOCALAPPDATA" with
         | Some p -> Filename.concat p "LearningABook"
         | None -> legacy)
      else legacy

(** 复制文件（跨平台，替代 Sys.command "cp"） *)
let copy_file src dst =
  let ic = open_in_bin src in
  let oc = open_out_bin dst in
  let buf = Bytes.create 4096 in
  let rec loop () =
    match input ic buf 0 4096 with
    | 0 -> ()
    | n -> output oc buf 0 n; loop ()
  in
  (try loop () with e -> close_in ic; close_out oc; raise e);
  close_in ic;
  close_out oc

(** 初始化 i18n 翻译文件 *)
let init_i18n (data_dir : string) (db : Db.t) =
  let i18n_dir = Filename.concat data_dir "i18n" in
  mkdir_p i18n_dir;
  (* 从 assets 目录复制翻译文件到数据目录，始终覆盖确保最新。
     assets 优先从 exe 所在目录（MSIX/安装版）查找，其次向上/当前目录（开发版）。 *)
  (match find_asset_dir "i18n" with
   | None ->
       Printf.eprintf "[main] Warning: cannot find assets/i18n\n%!"
   | Some src_dir ->
       try
         let files = Sys.readdir src_dir in
         Array.iter (fun f ->
           if Filename.check_suffix f ".json" then
             let src = Filename.concat src_dir f in
             let dst = Filename.concat i18n_dir f in
             if Sys.file_exists src then
               copy_file src dst
         ) files
       with Sys_error _ ->
         Printf.eprintf "[main] Warning: cannot read i18n source dir %s\n%!" src_dir);
  Locale.load_from_dir i18n_dir;
  (match Db.load_setting db "language" with
   | Some lang_str -> Locale.set_lang (Locale.lang_from_string lang_str)
   | None ->
       (* 未保存语言偏好时跟随系统语言；不在支持列表时回退英文 *)
       match Translate.system_target_lang () with
       | Some code -> Locale.set_lang code
       | None -> Locale.set_lang Locale.default_lang)

(** 初始化内置字体：复制到数据目录，返回首选字体绝对路径 *)
let init_fonts (data_dir : string) : string option =
  let fonts_dir = Filename.concat data_dir "fonts" in
  mkdir_p fonts_dir;
  let src_dirs =
    match find_asset_dir "fonts" with
    | Some d -> [d]
    | None -> []
  in
  let copied = ref [] in
  List.iter (fun src_dir ->
    if Sys.file_exists src_dir && Sys.is_directory src_dir then
      try
        let files = Sys.readdir src_dir in
        Array.iter (fun f ->
          let lower = String.lowercase_ascii f in
          if Filename.check_suffix lower ".ttf"
             || Filename.check_suffix lower ".ttc"
             || Filename.check_suffix lower ".otf" then begin
            let src = Filename.concat src_dir f in
            let dst = Filename.concat fonts_dir f in
            if Sys.file_exists src then begin
              copy_file src dst;
              copied := dst :: !copied
            end
          end else if Filename.check_suffix lower ".txt" then begin
            (* 字体许可证（如 OFL）随字体一起复制，满足再分发要求 *)
            let src = Filename.concat src_dir f in
            let dst = Filename.concat fonts_dir f in
            if Sys.file_exists src then copy_file src dst
          end
        ) files
      with Sys_error _ -> ()
  ) src_dirs;
  (* 优先选择较小的字体文件（加载更快） *)
  match !copied with
  | [] -> None
  | fonts ->
      let sorted = List.sort (fun a b ->
        let sa = (try (Unix.stat a).Unix.st_size with _ -> 0) in
        let sb = (try (Unix.stat b).Unix.st_size with _ -> 0) in
        compare sa sb
      ) fonts in
      Some (List.hd sorted)

(** 自动判断模式：
    - main.exe（native）→ Dynlink.is_native = true  → 静态编译
    - main.bc （bytecode）→ Dynlink.is_native = false → 动态加载 .cmo *)
let mode = if Dynlink.is_native then `Static else `Dynamic

let () =
  let data_dir = get_data_dir () in
  mkdir_p data_dir;
  let db_path = Filename.concat data_dir "data.db" in
  let db = Db.init db_path in

  init_i18n data_dir db;
  Network_proxy.load_from_setting (Db.load_setting db "proxy_url");

  let kernel = Kernel.create () in
  let plugin_dir = Filename.concat data_dir "plugins" in
  mkdir_p plugin_dir;

  (match mode with
   | `Static ->
       (* 核心阅读服务：参与生命周期与请求分发，但不是可启停插件 *)
       Reader.set_db db;
       Kernel.register_core kernel (module Reader);
   | `Dynamic ->
       Dynamic_loader.set_kernel kernel;
       Dynamic_loader.scan_and_load plugin_dir);

  (* 核心服务：全文搜索（通过 Kernel.request "Search" 查询） *)
  Search.set_kernel kernel;
  Kernel.register_core kernel (module Search);

  (* 核心服务：固定页缩略图（通过 Kernel.request "Thumbnails" 查询） *)
  Thumbnails.set_kernel kernel;
  Kernel.register_core kernel (module Thumbnails);

  (* 格式插件：统一通过内核插件框架注册（可启停并持久化）；
     启用时由适配器把解析器加入 Book_format 活动注册表，禁用时自动注销 *)
  Kernel.register kernel (module Format_plugin.Make_text (Epub_format));
  Kernel.register kernel (module Format_plugin.Make_text (Mobi_format));
  Kernel.register kernel (module Format_plugin.Make_text (Fb2_format));
  Kernel.register kernel (module Format_plugin.Make_text (Rtf_format));
  Kernel.register kernel (module Format_plugin.Make_text (Html_format));
  Kernel.register kernel (module Format_plugin.Make_text (Md_format));
  Kernel.register kernel (module Format_plugin.Make_text (Txt_format));
  Kernel.register kernel (module Format_plugin.Make_text (Org_format));
  Kernel.register kernel (module Format_plugin.Make_fixed (Pdf_format));
  Kernel.register kernel (module Format_plugin.Make_fixed (Cbz_format));
  Kernel.register kernel (module Format_plugin.Make_fixed (Cbr_format));

  (* GUI 功能插件：实现 Gui_plugin_intf.GUI_PLUGIN 后在此注册到默认注册表。
     主窗口构建界面时会注入 gui_context 并调用 on_gui_load、派发书籍/翻页/主题等事件；
     插件可通过 menu_items / toolbar_items 向“工具”等菜单与工具栏添加界面入口。 *)
  Gui_plugin_registry.register Gui_plugin_registry.default
    (module Reading_progress_plugin);
  Gui_plugin_registry.register Gui_plugin_registry.default
    (module Document_tools_plugin);
  Gui_plugin_registry.register Gui_plugin_registry.default
    (module Notes_panel_plugin);
  Gui_plugin_registry.register Gui_plugin_registry.default
    (module Translate_plugin);
  Gui_plugin_registry.register Gui_plugin_registry.default
    (module Classroom_plugin);
  (* 外部插件系统：扫描 data_dir/plugins/<id>/manifest.json，
     通过隐藏桥接插件向 GUI 贡献点提供进程外插件能力 *)
  External_plugins.scan_plugins ~data_dir ~host_version:Ui_dialogs.app_version;
  External_plugins.load_enabled_states
    ~get_setting:(fun key -> Db.load_setting db key);
  Gui_plugin_registry.register_hidden Gui_plugin_registry.default
    (module External_plugins_plugin);
  Gui_plugin_registry.register_hidden Gui_plugin_registry.default
    (module Native_plugins_plugin);

  (* 内置插件：阅读进度与本次会话统计（插件菜单 + 工具栏入口 + 插件间请求）。
     新增第三方 GUI 插件可仿照：
     Gui_plugin_registry.register Gui_plugin_registry.default (module My_gui_plugin); *)

  (* 恢复上次插件管理弹窗中保存的启用/禁用状态（由注册表统一处理） *)
  Gui_plugin_registry.load_enabled_states Gui_plugin_registry.default
    ~get_setting:(fun key -> Db.load_setting db key);
  Kernel.load_enabled_states kernel
    ~get_setting:(fun key -> Db.load_setting db key);

  (match Db.load_setting db "theme" with
   | Some "dark" -> Kernel.set_theme kernel `Dark
   | Some "paper" -> Kernel.set_theme kernel `Paper
   | Some "ocean" -> Kernel.set_theme kernel `Ocean
   | Some "forest" -> Kernel.set_theme kernel `Forest
   | Some "custom" -> Kernel.set_theme kernel `Custom
   | Some "light" -> Kernel.set_theme kernel `Light
   | _ -> ());

  (* 复制内置字体到数据目录，供字体选择器和阅读区使用 *)
  let _ = init_fonts data_dir in
  let initial_file = ref None in
  let new_window = ref false in
  let window_x = ref None in
  let window_y = ref None in
  let argc = Array.length Sys.argv in
  let i = ref 1 in
  while !i < argc do
    let arg = Sys.argv.(!i) in
    (match arg with
     | "--new-window" ->
         new_window := true;
         incr i
     | "--window-x" when !i + 1 < argc ->
         (match int_of_string_opt Sys.argv.(!i + 1) with
          | Some v -> window_x := Some v
          | None -> ());
         i := !i + 2
     | "--window-y" when !i + 1 < argc ->
         (match int_of_string_opt Sys.argv.(!i + 1) with
          | Some v -> window_y := Some v
          | None -> ());
         i := !i + 2
     | s when String.length s > 0 && s.[0] <> '-' && !initial_file = None ->
         initial_file := Some s;
         incr i
     | _ -> incr i)
  done;
  let initial_window_pos =
    match !window_x, !window_y with
    | Some x, Some y -> Some (x, y)
    | _ -> None
  in
  Main_window.run_app ~new_window:!new_window ~initial_file:!initial_file
    ~initial_window_pos kernel db None
