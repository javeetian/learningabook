open Printf

(** EPUB 解析结果 *)
type epub_data = {
  title       : string;
  author      : string;
  chapters    : chapter list;
  total_chars : int;
}

and chapter = {
  c_title   : string;
  c_paragraphs : paragraph list;
}

and paragraph = {
  p_text : string;
  p_tag  : string;
}

(* ── XML 辅助 ── *)

(** 从信号流中提取元素内容文本 *)
let extract_text signals =
  let buf = Buffer.create 64 in
  let skip = ref 0 in
  List.iter (fun signal ->
    match signal with
    | `Start_element (("", tag), _) when tag = "script" || tag = "style" ->
        incr skip
    | `End_element when !skip > 0 ->
        decr skip
    | `Text texts when !skip = 0 ->
        List.iter (Buffer.add_string buf) texts
    | _ -> ()
  ) signals;
  Buffer.contents buf

(** 解析 EPUB 文件 *)
let parse (file_path : string) : (epub_data, string) result =
  try
    (* 1. 打开 ZIP *)
    let zip = Zip.open_in file_path in
    Fun.protect ~finally:(fun () -> Zip.close_in zip) (fun () ->
      (* 2. 读取 META-INF/container.xml *)
      let container_entry =
        try Zip.find_entry zip "META-INF/container.xml"
        with Not_found -> failwith "Invalid EPUB: missing META-INF/container.xml" in
      let container_xml = Zip.read_entry zip container_entry in
      let container_signals = Markup.(parse_xml (string container_xml) |> signals |> to_list) in

      (* 3. 提取 rootfile full-path *)
      let opf_path = ref None in
      let in_rootfile = ref false in
      List.iter (fun signal ->
        match signal with
        | `Start_element ((_, "rootfile"), attrs) ->
            in_rootfile := true;
            List.iter (fun ((_, k), v) ->
              if k = "full-path" then opf_path := Some v
            ) attrs
        | `End_element -> in_rootfile := false
        | _ -> ()
      ) container_signals;
      let opf_path = match !opf_path with
        | Some p -> p
        | None -> failwith "Invalid EPUB: no rootfile found in container.xml" in

      (* 4. 解析 .opf 获取元数据和 spine *)
      let opf_entry =
        try Zip.find_entry zip opf_path
        with Not_found -> failwith (sprintf "Invalid EPUB: missing %s" opf_path) in
      let opf_dir = Filename.dirname opf_path in
      let opf_xml = Zip.read_entry zip opf_entry in
      let opf_signals = Markup.(parse_xml (string opf_xml) |> signals |> to_list) in

      let title = ref "Unknown" in
      let author = ref "Unknown" in
      let in_metadata = ref false in
      let in_title = ref false in
      let in_creator = ref false in
      let spine_items = ref [] in
      let manifest = Hashtbl.create 32 in

      List.iter (fun signal ->
        match signal with
        | `Start_element ((_, "metadata"), _) -> in_metadata := true
        | `End_element when !in_metadata && not !in_title && not !in_creator ->
            in_metadata := false
        | `Start_element ((_, "title"), _) when !in_metadata ->
            in_title := true
        | `End_element when !in_title -> in_title := false
        | `Text texts when !in_title ->
            title := String.concat "" texts
        | `Start_element ((_, "creator"), attrs) when !in_metadata ->
            in_creator := true;
            List.iter (fun ((_, k), v) ->
              if k = "role" && v = "aut" then ()
            ) attrs
        | `End_element when !in_creator -> in_creator := false
        | `Text texts when !in_creator ->
            author := String.concat "" texts
        (* manifest: id → href 映射 *)
        | `Start_element ((_, "item"), attrs) ->
            let id = ref None in
            let href = ref None in
            List.iter (fun ((_, k), v) ->
              if k = "id" then id := Some v;
              if k = "href" then href := Some v
            ) attrs;
            (match !id, !href with
             | Some i, Some h -> Hashtbl.add manifest i h
             | _ -> ())
        (* spine: 阅读顺序 *)
        | `Start_element ((_, "itemref"), attrs) ->
            List.iter (fun ((_, k), v) ->
              if k = "idref" then
                match Hashtbl.find_opt manifest v with
                | Some href -> spine_items := href :: !spine_items
                | None -> ()
            ) attrs
        | _ -> ()
      ) opf_signals;

      let spine_items = List.rev !spine_items in

      (* 5. 按 spine 顺序解析各 XHTML 文件 *)
      let total_chars = ref 0 in
      let chapters = List.mapi (fun i href ->
        let ch_title = ref (sprintf "Chapter %d" (i + 1)) in
        let paragraphs = ref [] in
        (try
           let ch_entry = Zip.find_entry zip
               (if opf_dir = "." then href else Filename.concat opf_dir href) in
           let ch_xml = Zip.read_entry zip ch_entry in
           let ch_signals = Markup.(parse_xml (string ch_xml) |> signals |> to_list) in

           (* 提取标题和段落 *)
           let in_h = ref None in
           let in_p = ref false in
           List.iter (fun signal ->
             match signal with
             | `Start_element ((_, tag), _) when tag = "h1" || tag = "h2" || tag = "h3" ->
                 in_h := Some tag
             | `End_element when !in_h <> None ->
                 in_h := None
             | `Text texts when !in_h <> None ->
                 let t = String.concat "" texts |> String.trim in
                 if t <> "" then ch_title := t
             | `Start_element ((_, "p"), _) -> in_p := true
             | `End_element when !in_p -> in_p := false
             | `Text texts when !in_p ->
                 let t = String.concat "" texts |> String.trim in
                 if t <> "" then begin
                   total_chars := !total_chars + String.length t;
                   paragraphs := { p_text = t; p_tag = "p" } :: !paragraphs
                 end
             | _ -> ()
           ) ch_signals;
           paragraphs := List.rev !paragraphs;

           (* 如果该章没有提取到段落，尝试全文提取 *)
           (if !paragraphs = [] then
              let full_text = extract_text ch_signals in
              let text = String.trim full_text in
              if text <> "" then begin
                total_chars := !total_chars + String.length text;
                paragraphs := [{ p_text = text; p_tag = "p" }]
              end);
         with Not_found ->
           eprintf "[EPUB] Warning: spine item not found: %s\n%!" href);
        { c_title = !ch_title; c_paragraphs = !paragraphs }
      ) spine_items in

      let data = {
        title = !title;
        author = !author;
        chapters;
        total_chars = !total_chars;
      } in
      Ok data)
  with
  | Failure msg -> Error msg
  | exn -> Error (Printexc.to_string exn)
