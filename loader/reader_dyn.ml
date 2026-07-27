(** 动态加载入口 —— 编译为 .cmo 分发 *)
let () = Dynamic_loader.register_plugin (module Reader)
