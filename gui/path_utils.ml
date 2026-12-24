(** 路径规范化与 Windows 路径比较工具。 *)

(** 路径规范化：Windows 下把 / 转为 \，并为 `/soft/books/...` 这类缺少盘符的
    根相对路径补上当前盘符；macOS/Linux 保持原有 POSIX 路径不变 *)
let normalize_path (path : string) : string =
  let path = String.trim path in
  if path = "" || not Sys.win32 then path
  else begin
    let p = String.map (fun c -> if c = '/' then '\\' else c) path in
    let is_letter c =
      (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
    in
    let has_drive =
      String.length p >= 2 && p.[1] = ':' && is_letter p.[0]
    in
    let current_drive () =
      let from_path s =
        if String.length s >= 2 && s.[1] = ':' && is_letter s.[0] then
          Some (String.sub s 0 2)
        else None
      in
      match (try from_path (Sys.getcwd ()) with _ -> None) with
      | Some _ as d -> d
      | None ->
          (match Sys.getenv_opt "SystemDrive" with
           | Some s -> from_path s
           | None -> None)
    in
    if has_drive then p
    else if String.length p >= 2 && p.[0] = '\\' && p.[1] = '\\' then p
    else if String.length p >= 1 && p.[0] = '\\' then
      (match current_drive () with
       | Some d -> d ^ p
       | None -> p)
    else
      (try
         let cwd =
           String.map (fun c -> if c = '/' then '\\' else c) (Sys.getcwd ())
         in
         let n = String.length cwd in
         let cwd =
           if n > 0 && cwd.[n - 1] = '\\' then String.sub cwd 0 (n - 1)
           else cwd
         in
         if cwd = "" then p else cwd ^ "\\" ^ p
       with _ -> p)
  end

let same_path a b =
  if Sys.win32 then String.lowercase_ascii a = String.lowercase_ascii b
  else a = b
