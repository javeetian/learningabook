(** 最近文件列表：读写设置、去重规范化、显示用标签。 *)

open Path_utils

(** ── 最近文件（设置 recent_files 保存 JSON 路径列表，最多 20 个） ── *)
let recent_files_limit = 20

let take_n n xs =
  let rec loop k acc = function
    | [] -> List.rev acc
    | _ when k <= 0 -> List.rev acc
    | x :: rest -> loop (k - 1) (x :: acc) rest
  in
  loop n [] xs

let read_recent_files (db : Db.t) : string list =
  match Db.load_setting db "recent_files" with
  | None -> []
  | Some raw ->
      (try
         match Yojson.Basic.from_string raw with
         | `List items ->
             items
             |> List.filter_map (function
                  | `String p when String.trim p <> "" -> Some p
                  | _ -> None)
         | _ -> []
       with _ -> [])

let save_recent_files (db : Db.t) (files : string list) : unit =
  let files = take_n recent_files_limit files in
  let json = `List (List.map (fun p -> `String p) files) in
  (try Db.save_setting db "recent_files" (Yojson.Basic.to_string json)
   with _ -> ())

let remember_recent_file (db : Db.t) (path : string) : unit =
  let path = normalize_path path in
  if path <> "" then begin
    let existing = read_recent_files db |> List.map normalize_path in
    let files = path :: List.filter (fun p -> not (same_path p path)) existing in
    let rec dedup seen = function
      | [] -> []
      | x :: rest ->
          if List.exists (same_path x) seen then dedup seen rest
          else x :: dedup (x :: seen) rest
    in
    save_recent_files db (dedup [] files)
  end

let recent_files_for_display (db : Db.t) : string list =
  read_recent_files db
  |> List.map normalize_path
  |> List.filter (fun p -> try Sys.file_exists p with _ -> false)
  |> take_n recent_files_limit

let recent_file_label (path : string) : string =
  let path = normalize_path path in
  let base = Filename.basename path in
  let dir = Filename.dirname path in
  let raw =
    if dir = "" || dir = "." || dir = base then base
    else base ^ "  —  " ^ dir
  in
  let max_chars = 56 in
  let n = String.length raw in
  let i = ref 0 and count = ref 0 in
  while !i < n && !count < max_chars do
    i := Engine.utf8_next_pos raw !i;
    incr count
  done;
  if !i < n then String.sub raw 0 !i ^ "…" else raw
