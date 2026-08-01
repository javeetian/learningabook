(** 在 Tsdl_image / Tsdl_ttf 初始化之前预加载 SDL2 辅助 DLL *)
let () =
  if Sys.win32 then begin
    let dll_dir =
      Filename.dirname (Sys.executable_name) in
    let load dll_name =
      let path = Filename.concat dll_dir dll_name in
      try
        (* 使用 flexdll 的 Dl.dlopen 加载 DLL，注册符号到 flexdll 的符号表 *)
        let (_ : bool) = Dynlink.is_native in
        (* Dynlink.loadfile_private 会触发 flexdll 加载 DLL *)
        Dynlink.loadfile path
      with _ ->
        (* 也尝试仅用文件名 *)
        try Dynlink.loadfile dll_name
        with exn ->
          Printf.eprintf "[preload] Cannot load %s: %s\n%!" dll_name (Printexc.to_string exn)
    in
    load "SDL2_image.dll";
    load "SDL2_ttf.dll"
  end
