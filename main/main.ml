(** 递归创建目录（跨平台，替代 Sys.command "mkdir -p"） *)
let _ = Preload.touch ()  (* 强制链接 Preload 模块，确保 DLL 在 tsdl 之前加载 *)

let rec mkdir_p dir =
  if Sys.file_exists dir then
    if Sys.is_directory dir then () else failwith (dir ^ " exists but is not a directory")
  else begin
    mkdir_p (Filename.dirname dir);
    Unix.mkdir dir 0o755
  end

(** 获取数据目录路径（跨平台） *)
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
      Filename.concat home ".local/share/learningabook"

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
  (* 从源码 assets 目录复制翻译文件到数据目录，始终覆盖确保最新 *)
  let src_dir = "assets/i18n" in
  (try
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
   | None -> ())

(** 初始化内置字体：复制到数据目录，返回首选字体绝对路径 *)
let init_fonts (data_dir : string) : string option =
  let fonts_dir = Filename.concat data_dir "fonts" in
  mkdir_p fonts_dir;
  let src_dirs = ["assets/fonts"] in
  let copied = ref [] in
  List.iter (fun src_dir ->
    if Sys.file_exists src_dir && Sys.is_directory src_dir then
      try
        let files = Sys.readdir src_dir in
        Array.iter (fun f ->
          let lower = String.lowercase_ascii f in
          if Filename.check_suffix lower ".ttf"
             || Filename.check_suffix lower ".ttc"
             || Filename.check_suffix lower ".otf" then
            let src = Filename.concat src_dir f in
            let dst = Filename.concat fonts_dir f in
            if Sys.file_exists src then begin
              copy_file src dst;
              copied := dst :: !copied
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

  let kernel = Kernel.create () in

  (match mode with
   | `Static ->
       Reader.set_db db;
       Notes.set_db db;
       Kernel.register kernel (module Reader);
       Kernel.register kernel (module Notes);
   | `Dynamic ->
       Dynamic_loader.set_kernel kernel;
       let plugin_dir = Filename.concat data_dir "plugins" in
       mkdir_p plugin_dir;
       Dynamic_loader.scan_and_load plugin_dir);

  (match Db.load_setting db "theme" with
   | Some "dark" -> Kernel.toggle_theme kernel
   | _ -> ());

  (* 复制内置字体到数据目录，供字体选择器和阅读区使用 *)
  let _ = init_fonts data_dir in
  Main_window.run_app kernel db None
