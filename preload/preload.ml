(** 预加载 SDL2 等运行时 DLL 到 flexdll 符号表。
    作为模块初始化副作用在 tsdl/bogue/gui 之前执行。 *)
let () =
  if Sys.win32 then begin
    let dll_dir =
      try Filename.dirname Sys.executable_name
      with _ -> Filename.dirname Sys.argv.(0)
    in
    Printf.eprintf "[preload] dll_dir=%s\n%!" dll_dir;
    let load dll_name =
      let path = Filename.concat dll_dir dll_name in
      Printf.eprintf "[preload] loading %s...\n%!" path;
      try
        Dynlink.loadfile_private path;
        Printf.eprintf "[preload]   OK\n%!"
      with exn ->
        Printf.eprintf "[preload]   FAIL: %s\n%!" (Printexc.to_string exn)
    in
    load "SDL2.dll";
    load "SDL2_image.dll";
    load "SDL2_ttf.dll"
  end

(** 占位函数：防止链接器消除本模块 *)
let touch () = ()
