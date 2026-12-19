(** 预加载 SDL2 等运行时 DLL 到 flexdll 符号表。
    作为模块初始化副作用在 tsdl/bogue/gui 之前执行。 *)

(** Bogue 的 Text_input 在模块初始化时缓存 Theme.text_font，
    之后再调用 Theme.set_text_font 不会影响输入框。这里在 Bogue
    初始化之前把默认文本字体指向一个含中文字形的字体，避免输入框
    里的中文（以及工具栏数字）显示为方框或空白。 *)
let set_default_text_font () =
  if Sys.getenv_opt "BOGUE_TEXT_FONT" = None then begin
    let exe_dir =
      try Filename.dirname Sys.executable_name with _ -> "." in
    let home =
      match Sys.getenv_opt "USERPROFILE" with
      | Some p -> p
      | None -> (try Sys.getenv "HOME" with Not_found -> ".") in
    (* exe-dir (MSIX/install) / dev tree / cwd / data-dir / Windows system fonts *)
    let candidates = [
      Filename.concat exe_dir "assets/fonts/LXGWWenKai-Regular.ttf";
      Filename.concat exe_dir "../../../assets/fonts/LXGWWenKai-Regular.ttf";
      "assets/fonts/LXGWWenKai-Regular.ttf";
      Filename.concat home ".local/share/learningabook/fonts/LXGWWenKai-Regular.ttf";
      (match Sys.getenv_opt "LOCALAPPDATA" with
       | Some p -> Filename.concat p "LearningABook/fonts/LXGWWenKai-Regular.ttf"
       | None -> "assets/fonts/LXGWWenKai-Regular.ttf");
      "C:/Windows/Fonts/msyh.ttc";
      "C:/Windows/Fonts/simhei.ttf";
    ] in
    match List.find_opt Sys.file_exists candidates with
    | Some path ->
        (try Unix.putenv "BOGUE_TEXT_FONT" path
         with _ -> ())
    | None -> ()
  end

let () = set_default_text_font ()

(* Windows 下 SDL2 默认可能不显示输入法候选词窗口，开启 IME UI *)
let () =
  (try Unix.putenv "SDL_IME_SHOW_UI" "1" with _ -> ());
  (try Unix.putenv "SDL_IME_INTERNAL_EDITING" "1" with _ -> ())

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
