(** CBR 解析器：调用 7-Zip 将 RAR 解包到临时目录，按自然顺序生成固定版式页面。 *)

open Comic_common

let skipped_relative (rel : string) : bool =
  let p = normalize_sep rel in
  if p = "" then true
  else
    String.split_on_char '/' p
    |> List.exists (fun seg ->
         seg = "__MACOSX"
         || (String.length seg > 0 && seg.[0] = '.'))

let find_7z () : string option =
  let dir = Filename.dirname Sys.executable_name in
  let envs =
    [Sys.getenv_opt "LEARNINGABOOK_7Z"; Sys.getenv_opt "SEVENZIP"]
    |> List.filter_map (fun x -> match x with Some s when s <> "" -> Some s | _ -> None)
  in
  let candidates =
    envs @ [
      Filename.concat dir "7z.exe";
      Filename.concat dir "tools/7z.exe";
      "C:/Program Files/7-Zip/7z.exe";
      "C:/Program Files (x86)/7-Zip/7z.exe";
      "7z.exe";
    ]
  in
  List.find_opt (fun p -> p = "7z.exe" || Sys.file_exists p) candidates

let make_temp_dir archive =
  let key =
    Digest.to_hex
      (Digest.string
         (archive ^ string_of_float (Unix.gettimeofday ())
          ^ string_of_int (Unix.getpid ())))
  in
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      ("learningabook_cbr_" ^ key)
  in
  (try Unix.mkdir dir 0o755 with _ -> ());
  dir

let status_code = function
  | Unix.WEXITED n -> n
  | Unix.WSIGNALED n | Unix.WSTOPPED n -> -n

let extract ~(sevenzip : string) ~(archive : string) ~(dir : string)
    : (unit, string) result =
  let log_path = Filename.concat dir ".7z.log" in
  let fd =
    Unix.openfile log_path [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o644
  in
  let null_in =
    try Unix.openfile (if Sys.win32 then "NUL" else "/dev/null")
          [Unix.O_RDONLY] 0
    with _ -> Unix.stdin
  in
  let args =
    [| sevenzip; "x"; "-y"; "-bd"; "-o" ^ dir; "--"; archive |]
  in
  let run () =
    let pid =
      Unix.create_process sevenzip args null_in fd fd
    in
    let _, status = Unix.waitpid [] pid in
    (if null_in <> Unix.stdin then try Unix.close null_in with _ -> ());
    Unix.close fd;
    if status = Unix.WEXITED 0 then Ok ()
    else begin
      let log =
        try read_file log_path with _ -> ""
      in
      let log =
        let s = String.trim log in
        if String.length s > 600 then String.sub s 0 600 ^ "..." else s
      in
      Error (Printf.sprintf "7-Zip failed to extract CBR (exit %d): %s"
               (status_code status) log)
    end
  in
  try run ()
  with e ->
    (try Unix.close fd with _ -> ());
    (try if null_in <> Unix.stdin then Unix.close null_in with _ -> ());
    Error (Printf.sprintf "Failed to run 7-Zip: %s" (Printexc.to_string e))

let walk_images (root : string) : (string * string) list =
  let results = ref [] in
  let rec walk dir =
    try
      Array.iter (fun name ->
        let path = Filename.concat dir name in
        if Sys.is_directory path then walk path
        else begin
          let rel =
            let prefix = root ^ Filename.dir_sep in
            if String.length path > String.length prefix
               && String.sub path 0 (String.length prefix) = prefix then
              String.sub path (String.length prefix)
                (String.length path - String.length prefix)
            else Filename.basename path
          in
          if is_image_name name && not (skipped_relative rel) then
            results := (rel, path) :: !results
        end
      ) (Sys.readdir dir)
    with _ -> ()
  in
  walk root;
  List.sort (fun (a, _) (b, _) -> natural_compare a b) !results

let open_document (path : string) : (Book_format.fixed_document, string) result =
  match find_7z () with
  | None ->
      Error "CBR requires 7-Zip (7z.exe not found next to the application or in PATH)"
  | Some sevenzip ->
      let dir = make_temp_dir path in
      (match extract ~sevenzip ~archive:path ~dir with
       | Error msg ->
           remove_tree dir;
           Error msg
       | Ok () ->
           let files = walk_images dir in
           if files = [] then begin
             remove_tree dir;
             Error "CBR archive contains no supported image pages"
           end else begin
             let closed = ref false in
             let close () =
               if not !closed then begin
                 closed := true;
                 remove_tree dir
               end
             in
             let pages = Array.of_list
               (List.map (fun (rel, full) ->
                  {
                    ps_name = rel;
                    ps_load = (fun () ->
                      if !closed then Error "CBR archive is closed"
                      else
                        try Ok (read_file full)
                        with exn -> Error (Printexc.to_string exn));
                  }
                ) files)
             in
             let base = Filename.basename path in
             let title =
               try Filename.chop_extension base with Invalid_argument _ -> base
             in
             Printf.eprintf "[CBR] opened %s: pages=%d (7-Zip: %s)\n%!"
               path (Array.length pages) sevenzip;
             Ok (make_document ~title ~author:"Unknown" ~pages ~close)
           end)
