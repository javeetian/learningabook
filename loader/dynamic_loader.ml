(** 动态插件加载器 —— 字节码方案

    插件以预编译的 .cmo 文件分发，运行时无需 ocamlc 编译器，
    仅需 ocamlrun（~2MB）即可通过 Dynlink 加载。 *)

(** 等待注册的插件队列（在 kernel 就绪前暂存） *)
let pending : (module Plugin_intf.PLUGIN) list ref = ref []
let kernel_ref : Kernel.t option ref = ref None

(** 设置目标内核 *)
let set_kernel (k : Kernel.t) =
  kernel_ref := Some k;
  (* 注册所有等待中的插件 *)
  List.iter (fun p -> Kernel.register k p) (List.rev !pending);
  pending := []

(** 插件加载时调用此函数注册自身 *)
let register_plugin (module P : Plugin_intf.PLUGIN) =
  match !kernel_ref with
  | Some k -> Kernel.register k (module P)
  | None ->
      Printf.eprintf "[Loader] plugin '%s' loaded, waiting for kernel\n%!" P.name;
      pending := (module P) :: !pending

(** 加载单个 .cmo 文件 *)
let load_cmo (path : string) : bool =
  try
    Dynlink.loadfile path;
    true
  with
  | Dynlink.Error err ->
      Printf.eprintf "[Loader] Dynlink error loading %s: %s\n%!" path
        (Dynlink.error_message err);
      false
  | exn ->
      Printf.eprintf "[Loader] Failed to load %s: %s\n%!" path
        (Printexc.to_string exn);
      false

(** 扫描目录并加载所有 .cmo 文件 *)
let scan_and_load (plugin_dir : string) =
  Printf.eprintf "[Loader] Scanning %s for plugins...\n%!" plugin_dir;
  (try
     let entries = Sys.readdir plugin_dir in
     let cmo_files = Array.to_list entries
       |> List.filter (fun f -> Filename.check_suffix f ".cmo")
       |> List.sort String.compare in
     if cmo_files = [] then
       Printf.eprintf "[Loader] No .cmo plugins found in %s\n%!" plugin_dir
     else
       List.iter (fun f ->
         let path = Filename.concat plugin_dir f in
         Printf.eprintf "[Loader] Loading plugin: %s\n%!" f;
         if load_cmo path then
           Printf.eprintf "[Loader]   -> OK\n%!"
         else
           Printf.eprintf "[Loader]   -> FAILED\n%!"
       ) cmo_files
   with Sys_error msg ->
     Printf.eprintf "[Loader] Cannot read plugin directory %s: %s\n%!" plugin_dir msg)
