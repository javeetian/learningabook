open Book_format

type page_source = {
  ps_name : string;
  ps_load : unit -> (string, string) result;
}

let image_extensions = [
  ".jpg"; ".jpeg"; ".jpe"; ".jfif"; ".png"; ".gif"; ".bmp";
  ".webp"; ".tif"; ".tiff"; ".avif";
]

let lower_ext name =
  let name = String.map (fun c -> if c = '\\' then '/' else c) name in
  let base =
    match String.rindex_opt name '/' with
    | Some i -> String.sub name (i + 1) (String.length name - i - 1)
    | None -> name
  in
  String.lowercase_ascii (Filename.extension base)

let is_image_name name =
  List.mem (lower_ext name) image_extensions

let image_ext_of_name name =
  let ext = lower_ext name in
  if List.mem ext image_extensions then ext else ".png"

let normalize_sep s =
  String.map (fun c -> if c = '\\' then '/' else c) s

let is_digit c = c >= '0' && c <= '9'

(* 比较两个数字子串：先忽略前导零，再按长度、字典序比较。 *)
let compare_digit_run a ai an b bi bn =
  let ai = ref ai and bi = ref bi in
  while !ai < an && a.[!ai] = '0' do incr ai done;
  while !bi < bn && b.[!bi] = '0' do incr bi done;
  let la = an - !ai and lb = bn - !bi in
  if la <> lb then compare la lb
  else begin
    let rec loop k =
      if k >= la then 0
      else
        let ca = a.[!ai + k] and cb = b.[!bi + k] in
        if ca <> cb then compare ca cb else loop (k + 1)
    in
    loop 0
  end

let natural_compare a b =
  let a = String.lowercase_ascii (normalize_sep a) in
  let b = String.lowercase_ascii (normalize_sep b) in
  let la = String.length a and lb = String.length b in
  let rec loop i j =
    if i >= la && j >= lb then 0
    else if i >= la then -1
    else if j >= lb then 1
    else
      let ca = a.[i] and cb = b.[j] in
      if is_digit ca && is_digit cb then begin
        let ie = ref i and je = ref j in
        while !ie < la && is_digit a.[!ie] do incr ie done;
        while !je < lb && is_digit b.[!je] do incr je done;
        let c = compare_digit_run a i !ie b j !je in
        if c <> 0 then c else loop !ie !je
      end else if ca <> cb then compare ca cb
      else loop (i + 1) (j + 1)
  in
  loop 0 0

let u8 s i = if i >= 0 && i < String.length s then Char.code s.[i] else 0
let be16 s i = (u8 s i lsl 8) lor u8 s (i + 1)
let le16 s i = u8 s i lor (u8 s (i + 1) lsl 8)
let be32 s i =
  (u8 s i lsl 24) lor (u8 s (i + 1) lsl 16)
  lor (u8 s (i + 2) lsl 8) lor u8 s (i + 3)
let le32 s i =
  u8 s i lor (u8 s (i + 1) lsl 8)
  lor (u8 s (i + 2) lsl 16) lor (u8 s (i + 3) lsl 24)

let starts_with s prefix =
  let n = String.length s and m = String.length prefix in
  n >= m && String.sub s 0 m = prefix

let png_size s =
  if String.length s >= 24 && u8 s 0 = 0x89 && String.sub s 1 3 = "PNG" then
    (be32 s 16, be32 s 20)
  else (0, 0)

let gif_size s =
  if String.length s >= 10 && (starts_with s "GIF87a" || starts_with s "GIF89a") then
    (le16 s 6, le16 s 8)
  else (0, 0)

let jpeg_size s =
  let n = String.length s in
  let rec loop i =
    if i + 1 >= n then (0, 0)
    else if u8 s i <> 0xFF then loop (i + 1)
    else begin
      let j = ref (i + 1) in
      while !j < n && u8 s !j = 0xFF do incr j done;
      if !j >= n then (0, 0)
      else
        let marker = u8 s !j in
        if marker = 0xD8 || marker = 0x01 || (marker >= 0xD0 && marker <= 0xD7) then
          loop (!j + 1)
        else if marker = 0xD9 || marker = 0xDA then (0, 0)
        else if !j + 2 >= n then (0, 0)
        else begin
          let seg_len = be16 s (!j + 1) in
          if seg_len < 2 then (0, 0)
          else if (marker >= 0xC0 && marker <= 0xCF)
                  && marker <> 0xC4 && marker <> 0xC8 && marker <> 0xCC then
            if !j + 7 < n then
              (be16 s (!j + 6), be16 s (!j + 4))
            else (0, 0)
          else loop (!j + 1 + seg_len)
        end
    end
  in
  loop 2

let bmp_size s =
  if String.length s >= 26 && starts_with s "BM" then
    let w = le32 s 18 and h = le32 s 22 in
    let abs_h =
      if h land 0x80000000 <> 0 then (-h) land 0x7FFFFFFF else h
    in
    (abs w, abs_h)
  else (0, 0)

let webp_size s =
  if String.length s >= 30 && starts_with s "RIFF" && String.sub s 8 4 = "WEBP" then
    if String.sub s 12 4 = "VP8X" then
      let w = (u8 s 24) lor (u8 s 25 lsl 8) lor (u8 s 26 lsl 16) in
      let h = (u8 s 27) lor (u8 s 28 lsl 8) lor (u8 s 29 lsl 16) in
      (w + 1, h + 1)
    else (0, 0)
  else (0, 0)

let image_size s =
  let w, h = png_size s in
  if w > 0 && h > 0 then (w, h)
  else
    let w, h = gif_size s in
    if w > 0 && h > 0 then (w, h)
    else if String.length s >= 3 && u8 s 0 = 0xFF && u8 s 1 = 0xD8 then
      jpeg_size s
    else
      let w, h = bmp_size s in
      if w > 0 && h > 0 then (w, h)
      else webp_size s

let read_file path =
  let ic = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
    really_input_string ic (in_channel_length ic))

let rec remove_tree path =
  try
    if Sys.file_exists path then begin
      if Sys.is_directory path then begin
        Array.iter (fun name ->
          if name <> "." && name <> ".." then
            remove_tree (Filename.concat path name)
        ) (Sys.readdir path);
        (try Unix.rmdir path with _ -> ())
      end else
        (try Sys.remove path with _ -> ())
    end
  with _ -> ()

let make_document ~(title : string) ~(author : string)
    ~(pages : page_source array) ~(close : unit -> unit) : fixed_document =
  let n = Array.length pages in
  let page_infos = Array.init n (fun i ->
    {
      fp_index = i;
      fp_width = 0.0;
      fp_height = 0.0;
      fp_label = string_of_int (i + 1);
      fp_text = "";
    }
  ) in
  let closed = ref false in
  let close_once () =
    if not !closed then begin
      closed := true;
      (try close () with _ -> ())
    end
  in
  {
    fd_title = (if title <> "" then title else "Unknown");
    fd_author = (if author <> "" then author else "Unknown");
    fd_pages = page_infos;
    fd_outline = [];
    fd_render_page = (fun ~page ~max_width:_ ~max_height:_ ->
      if !closed then Error "Comic document is closed"
      else if page < 0 || page >= n then
        Error (Printf.sprintf "Page index out of range: %d" page)
      else
        match pages.(page).ps_load () with
        | Error msg -> Error msg
        | Ok data ->
            let w, h = image_size data in
            Ok {
              fi_ext = image_ext_of_name pages.(page).ps_name;
              fi_data = data;
              fi_width = w;
              fi_height = h;
            });
    fd_close = close_once;
    fd_render_page_theme = None;
    fd_page_layout = None;
    fd_page_links = None;
    fd_page_text = None;
  }
