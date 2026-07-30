(** 获取数据目录路径（跨平台） *)
let get_data_dir () =
  match Sys.getenv_opt "EBOOK_READER_DATA" with
  | Some p -> p
  | None ->
      let home = Sys.getenv "HOME" in
      Filename.concat home ".local/share/learningabook"

(** 自动判断模式：
    - main.exe（native）→ Dynlink.is_native = true  → 静态编译
    - main.bc （bytecode）→ Dynlink.is_native = false → 动态加载 .cmo *)
let mode = if Dynlink.is_native then `Static else `Dynamic

let () =
  let data_dir = get_data_dir () in
  let _ = Sys.command (Printf.sprintf "mkdir -p \"%s\"" data_dir) |> ignore in
  let db_path = Filename.concat data_dir "data.db" in
  let db = Db.init db_path in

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
       let _ = Sys.command (Printf.sprintf "mkdir -p \"%s\"" plugin_dir) |> ignore in
       Dynamic_loader.scan_and_load plugin_dir);

  (match Db.load_setting db "theme" with
   | Some "dark" -> Kernel.toggle_theme kernel
   | _ -> ());

  Main_window.run_app kernel db
