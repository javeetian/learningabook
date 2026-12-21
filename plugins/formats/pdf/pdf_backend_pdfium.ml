(** PDFium 后端：运行时动态加载 pdfium.dll，按需渲染页面为 PNG。 *)

open Book_format

type doc = int

let name = "pdfium"

let available () =
  try Pdfium_stub.available () with _ -> false

let open_document (path : string) : (doc, string) result =
  if not (available ()) then
    Error "PDFium library (pdfium.dll) not found or incomplete"
  else
    (try Ok (Pdfium_stub.open_doc path)
     with
     | Failure msg -> Error msg
     | e -> Error (Printexc.to_string e))

let page_count (doc : doc) : int =
  try Pdfium_stub.page_count doc with _ -> 0

let normalize_text (s : string) : string =
  let b = Buffer.create (String.length s) in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let code = Char.code s.[!i] in
    if code = 13 then begin
      if !i + 1 < n && Char.code s.[!i + 1] = 10 then incr i;
      Buffer.add_char b (Char.chr 10);
      incr i
    end else if code = 0 then
      incr i
    else begin
      Buffer.add_char b s.[!i];
      incr i
    end
  done;
  String.trim (Buffer.contents b)

let page_info (doc : doc) (i : int) : (fixed_page_info, string) result =
  try
    let w, h = Pdfium_stub.page_size doc i in
    let label =
      let l = try Pdfium_stub.page_label doc i with _ -> "" in
      if l <> "" then l else string_of_int (i + 1)
    in
    let text =
      try normalize_text (Pdfium_stub.page_text doc i) with _ -> ""
    in
    Ok {
      fp_index = i;
      fp_width = w;
      fp_height = h;
      fp_label = label;
      fp_text = text;
    }
  with
  | Failure msg -> Error msg
  | e -> Error (Printexc.to_string e)

let outline (doc : doc) : fixed_outline_entry list =
  try
    let count = ref 0 in
    let max_nodes = 5000 in
    let rec siblings bm depth acc =
      if bm = 0 || depth > 32 || !count >= max_nodes then acc
      else begin
        incr count;
        let page = try Pdfium_stub.bookmark_page doc bm with _ -> -1 in
        let title = try Pdfium_stub.bookmark_title bm with _ -> "" in
        let acc =
          if page >= 0 && title <> "" then
            { fo_title = title; fo_page = page; fo_depth = depth } :: acc
          else acc
        in
        let acc = children bm (depth + 1) acc in
        let next = try Pdfium_stub.bookmark_next doc bm with _ -> 0 in
        siblings next depth acc
      end
    and children parent depth acc =
      if depth > 32 || !count >= max_nodes then acc
      else begin
        let child = try Pdfium_stub.bookmark_first doc parent with _ -> 0 in
        siblings child depth acc
      end
    in
    let top = try Pdfium_stub.bookmark_first doc 0 with _ -> 0 in
    List.rev (siblings top 0 [])
  with _ -> []

let metadata (doc : doc) : string * string =
  let get tag = try Pdfium_stub.meta doc tag with _ -> "" in
  (get "Title", get "Author")

let render_page (doc : doc) ~(page : int) ~(max_width : int)
    ~(max_height : int) : (fixed_page_image, string) result =
  try
    let png, w, h = Pdfium_stub.render doc page max_width max_height in
    Ok {
      fi_ext = ".png";
      fi_data = png;
      fi_width = w;
      fi_height = h;
    }
  with
  | Failure msg -> Error msg
  | e -> Error (Printexc.to_string e)

let close (doc : doc) : unit =
  try Pdfium_stub.close doc with _ -> ()
