(** 预加载 SDL2 等运行时 DLL 到当前进程，供 tsdl/ctypes 查找符号。
    作为模块初始化副作用在 tsdl/bogue/gui 之前执行。 *)

external load_dll : string -> bool = "caml_preload_load_dll"

(** Bogue 主题/配置文件目录：优先 exe 同目录 assets/bogue/themes（打包版），
    开发版从构建目录向上查找仓库 assets。必须在 Bogue 初始化前设置，
    否则 Bogue 会尝试执行 ocamlfind，在商店沙盒环境中不可用。 *)
let set_default_bogue_dir () =
  if Sys.getenv_opt "BOGUE_DIR" = None then begin
    let exe_dir =
      try Filename.dirname Sys.executable_name with _ -> "." in
    let home =
      match Sys.getenv_opt "USERPROFILE" with
      | Some p -> p
      | None -> (try Sys.getenv "HOME" with Not_found -> ".") in
    let candidates = [
      Filename.concat exe_dir "assets/bogue/themes";
      Filename.concat exe_dir "../../../assets/bogue/themes";
      "assets/bogue/themes";
      Filename.concat home ".local/share/learningabook/assets/bogue/themes";
      (match Sys.getenv_opt "LOCALAPPDATA" with
       | Some p ->
           Filename.concat p "LearningABook/assets/bogue/themes"
       | None -> "assets/bogue/themes");
    ] in
    let is_dir p =
      try Sys.file_exists p && Sys.is_directory p with _ -> false in
    match List.find_opt is_dir candidates with
    | Some path -> (try Unix.putenv "BOGUE_DIR" path with _ -> ())
    | None -> ()
  end

let () = set_default_bogue_dir ()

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
      if load_dll path then
        Printf.eprintf "[preload]   OK\n%!"
      else
        Printf.eprintf "[preload]   FAIL\n%!"
    in
    load "SDL2.dll";
    load "SDL2_image.dll";
    load "SDL2_ttf.dll"
  end

(** 占位函数：防止链接器消除本模块 *)
let touch () = ()
