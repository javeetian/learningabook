(** 多标签页数据模型：标签记录、当前标签、持久化、窗口存在/合并请求辅助函数。 *)

open Runtime_state
open Path_utils

(* 多标签页状态：同一窗口内切换标签时仅保留当前书籍在内存中，
   切到其它标签会按路径重新打开并恢复该书上次阅读位置/PDF 视图状态 *)
type reader_tab = {
  tab_id : int;
  mutable tab_path : string;
  mutable tab_title : string;
}
let reader_tabs_ref : reader_tab list ref = ref []
let active_tab_id_ref : int ref = ref (-1)
let next_tab_id_ref : int ref = ref 1
let refresh_tabs_bar_ref : (unit -> unit) ref = ref (fun () -> ())
let new_tab_dialog_ref : (unit -> unit) ref = ref (fun () -> ())

(** ── 多标签页记录辅助 ── *)
let tab_by_id (id : int) : reader_tab option =
  List.find_opt (fun (t : reader_tab) -> t.tab_id = id) !reader_tabs_ref

let tab_by_path (path : string) : reader_tab option =
  let path = normalize_path path in
  List.find_opt (fun (t : reader_tab) -> same_path t.tab_path path)
    !reader_tabs_ref

let create_tab_record ?(activate = true) ?(title : string option)
    (path : string) : reader_tab =
  let path = normalize_path path in
  let id = !next_tab_id_ref in
  incr next_tab_id_ref;
  let title =
    match title with
    | Some t when String.trim t <> "" -> t
    | _ -> Filename.basename path
  in
  let tab : reader_tab = { tab_id = id; tab_path = path; tab_title = title } in
  reader_tabs_ref := !reader_tabs_ref @ [tab];
  if activate then active_tab_id_ref := id;
  tab

let remove_tab_record (id : int) : unit =
  reader_tabs_ref :=
    List.filter (fun (t : reader_tab) -> t.tab_id <> id) !reader_tabs_ref;
  (match !active_tab_id_ref with
   | aid when aid = id -> active_tab_id_ref := -1
   | _ -> ())

(** ── 多标签页持久化与跨窗口合并辅助 ── *)
let open_tabs_setting_key = "open_tabs"

let save_open_tabs_state () =
  if not !secondary_window_ref then
    match !db_ref with
    | None -> ()
    | Some db ->
        let tabs = !reader_tabs_ref in
        if tabs <> [] then begin
          let active_idx =
            let rec find i = function
              | [] -> 0
              | (t : reader_tab) :: rest ->
                  if t.tab_id = !active_tab_id_ref then i
                  else find (i + 1) rest
            in
            find 0 tabs
          in
          let json =
            Yojson.Basic.to_string
              (`Assoc [
                  ("active", `Int active_idx);
                  ("tabs",
                   `List (List.map
                            (fun (t : reader_tab) -> `String t.tab_path) tabs));
                ])
          in
          (try Db.save_setting db open_tabs_setting_key json with _ -> ())
        end

let load_saved_open_tabs (db : Db.t) : (string list * int) option =
  match Db.load_setting db open_tabs_setting_key with
  | None -> None
  | Some raw ->
      (try
         match Yojson.Basic.from_string raw with
         | `Assoc fields ->
             let active =
               match List.assoc_opt "active" fields with
               | Some (`Int n) -> max 0 n
               | _ -> 0
             in
             let paths =
               match List.assoc_opt "tabs" fields with
               | Some (`List items) ->
                   List.filter_map (function
                     | `String p when String.trim p <> "" -> Some (normalize_path p)
                     | _ -> None) items
               | _ -> []
             in
             let indexed = List.mapi (fun i p -> (i, p)) paths in
             let valid =
               List.filter_map (fun (i, p) ->
                 if Sys.file_exists p && not (Sys.is_directory p)
                    && Book_format.looks_like_supported p
                 then Some (i, p)
                 else None) indexed
             in
             if valid = [] then None
             else begin
               let rec active_pos i = function
                 | [] -> 0
                 | (orig, _) :: rest ->
                     if orig = active then i
                     else if orig > active then i
                     else active_pos (i + 1) rest
               in
               let active_idx =
                 let i = active_pos 0 valid in
                 max 0 (min i (List.length valid - 1))
               in
               Some (List.map snd valid, active_idx)
             end
         | _ -> None
       with _ -> None)

let window_presence_poll_ref : (unit -> unit) ref = ref (fun () -> ())

let window_presence_file_for (pid : int) : string =
  Filename.concat (Engine.get_data_dir ())
    (Printf.sprintf "window_presence_%d.json" pid)

let window_merge_request_file_for (pid : int) : string =
  Filename.concat (Engine.get_data_dir ())
    (Printf.sprintf "window_merge_%d.json" pid)

let write_file_atomic (path : string) (content : string) =
  let tmp = path ^ ".tmp." ^ string_of_int (Unix.getpid ()) in
  (try
     let oc = open_out_bin tmp in
     output_string oc content;
     close_out oc;
     (try if Sys.file_exists path then Sys.remove path with _ -> ());
     Sys.rename tmp path
   with e ->
     (try Sys.remove tmp with _ -> ());
     raise e)
