open Printf

(** EPUB 解析结果 *)
type epub_data = {
  title       : string;
  author      : string;
  chapters    : chapter list;
  total_chars : int;
  cover_image : (string * string) option;  (* (扩展名如 ".jpg", 图片字节) *)
}

and chapter = {
  c_title   : string;
  c_paragraphs : paragraph list;
  c_depth   : int;  (* 0 = 顶级, 1 = 子章节, ... *)
  c_is_cover : bool;  (* 是否为封面页章节 *)
}

and paragraph = {
  p_text : string;
  p_tag  : string;
}

(* ── XML 辅助 ── *)

(* ── NCX 解析（EPUB 2） ── *)

type ncx_entry = {
  ncx_title : string;
  ncx_src   : string;
  ncx_depth : int;  (* 嵌套深度：0=顶级 *)
}

(** 解析 NCX 文件的 navMap/navPoint 结构，保留嵌套层级 *)
let parse_ncx (xml : string) : ncx_entry list =
  (* 在 XML 字符串中追踪 navPoint 的开始/结束以计算深度 *)
  let depth_map = Hashtbl.create 32 in
  let depth = ref 0 in
  let np_index = ref 0 in
  let len = String.length xml in
  let pos = ref 0 in
  while !pos < len do
    (if !pos + 9 <= len && String.sub xml !pos 9 = "<navPoint" then begin
       Hashtbl.add depth_map !np_index !depth;
       incr np_index;
       incr depth
     end);
    (if !pos + 11 <= len && String.sub xml !pos 11 = "</navPoint>" then
       decr depth);
    incr pos
  done;
  (* 解析信号 *)
  let signals = Markup.(parse_xml (string xml) |> signals |> to_list) in
  let entries = ref [] in
  let in_navlabel = ref false in
  let in_text = ref false in
  let cur_title = ref "" in
  let cur_src = ref "" in
  let in_content = ref false in
  let entry_idx = ref 0 in
  List.iter (fun signal ->
    match signal with
    | `Start_element ((_, "navPoint"), _) ->
        cur_title := "";
        cur_src := ""
    | `Start_element ((_, "navLabel"), _) -> in_navlabel := true
    | `End_element when !in_navlabel && not !in_text -> in_navlabel := false
    | `Start_element ((_, "text"), _) when !in_navlabel -> in_text := true
    | `End_element when !in_text -> in_text := false
    | `Text texts when !in_text ->
        cur_title := String.concat "" texts |> String.trim
    | `Start_element ((_, "content"), attrs) ->
        in_content := true;
        List.iter (fun ((_, k), v) ->
          if k = "src" then cur_src := v
        ) attrs
    | `End_element when !in_content ->
        in_content := false;
        if !cur_title <> "" || !cur_src <> "" then begin
          let d = match Hashtbl.find_opt depth_map !entry_idx with
            | Some d -> d | None -> 0 in
          entries := { ncx_title = !cur_title; ncx_src = !cur_src; ncx_depth = d }
                     :: !entries;
          cur_title := "";
          cur_src := "";
          incr entry_idx
        end
    | _ -> ()
  ) signals;
  List.rev !entries

(* ── NAV 解析（EPUB 3） ── *)

(** 解析 NAV XHTML 文件中 <nav epub:type="toc"> 的 <a> 链接 *)
let parse_nav (xml : string) : (string * string) list =
  let signals = Markup.(parse_xml (string xml) |> signals |> to_list) in
  let entries = ref [] in
  let in_toc_nav = ref false in
  let in_a = ref false in
  let cur_href = ref "" in
  let cur_title = ref "" in
  List.iter (fun signal ->
    match signal with
    | `Start_element ((_, "nav"), attrs) ->
        (* 如果已经在 toc nav 中，遇到新 nav 就停止 *)
        if !in_toc_nav then in_toc_nav := false
        else
          List.iter (fun ((_, k), v) ->
            if k = "type" && v = "toc" then in_toc_nav := true
          ) attrs
    | `Start_element ((_, "a"), attrs) when !in_toc_nav ->
        in_a := true;
        cur_href := "";
        cur_title := "";
        List.iter (fun ((_, k), v) ->
          if k = "href" then cur_href := v
        ) attrs
    | `End_element when !in_a ->
        in_a := false;
        if !cur_title <> "" || !cur_href <> "" then begin
          entries := (!cur_title, !cur_href) :: !entries;
          cur_title := "";
          cur_href := ""
        end
    | `Text texts when !in_a ->
        let t = String.concat "" texts |> String.trim in
        if t <> "" then cur_title := t
    | _ -> ()
  ) signals;
  List.rev !entries

(* ── 路径辅助 ── *)

(** 去掉 URL fragment 部分 *)
let strip_fragment (path : string) : string =
  match String.split_on_char '#' path with
  | [] -> path
  | base :: _ -> base

(** zip 条目名统一使用正斜杠。
    某些 EPUB 的 OPF/container 使用反斜杠（Windows 路径），
    且 Windows 上 Filename.concat 也会产生反斜杠，导致 Zip.find_entry 找不到条目。 *)
let normalize_zip_path (path : string) : string =
  let path = String.map (fun c -> if c = Char.chr 92 then '/' else c) path in
  let parts = String.split_on_char '/' path in
  let rec resolve acc = function
    | [] -> List.rev acc
    | "" :: rest | "." :: rest -> resolve acc rest
    | ".." :: rest ->
        (match acc with
         | _ :: tl -> resolve tl rest
         | [] -> resolve [] rest)
    | seg :: rest -> resolve (seg :: acc) rest
  in
  let res = String.concat "/" (resolve [] parts) in
  if res = "" then "." else res

(** POSIX 风格的 dirname（按 '/' 分隔） *)
let dirname_posix (path : string) : string =
  match String.rindex_opt path '/' with
  | Some i when i > 0 -> String.sub path 0 i
  | Some _ -> "/"
  | None -> "."

(** 解析相对路径（相对于 opf_dir），结果总是 zip 内的正斜杠路径 *)
let resolve_path ~(opf_dir : string) (href : string) : string =
  (* 不能单独规范化 href，否则 "../Images/x.png" 的前导 .. 会在拼接前丢失 *)
  let href =
    String.map (fun c -> if c = Char.chr 92 then '/' else c)
      (strip_fragment href)
  in
  let href =
    if String.length href > 0 && href.[0] = '/' then
      String.sub href 1 (String.length href - 1)
    else href
  in
  let opf_dir = normalize_zip_path opf_dir in
  let joined =
    if opf_dir = "." || opf_dir = "" || opf_dir = "/" then href
    else opf_dir ^ "/" ^ href
  in
  normalize_zip_path joined

(* ── 段落提取（从 XHTML） ── *)

(** 从 XHTML 内容提取段落文本 *)
let extract_paragraphs ~zip ~base_path (xml : string) : paragraph list =
  let temp_image_for_entry entry_path =
    try
      let data = Zip.read_entry zip (Zip.find_entry zip entry_path) in
      let lower = String.lowercase_ascii entry_path in
      let exts = [".jpg"; ".jpeg"; ".png"; ".gif"; ".bmp"; ".webp"] in
      match List.find_opt (fun e -> Filename.check_suffix lower e) exts with
      | Some ext ->
          let path =
            Filename.concat (Filename.get_temp_dir_name ())
              ("learningabook_img_" ^ Digest.to_hex (Digest.string data) ^ ext)
          in
          if not (Sys.file_exists path) then begin
            let oc = open_out_bin path in
            output_string oc data;
            close_out oc
          end;
          Some path
      | None -> None
    with _ -> None
  in
  let image_path_for_href href =
    let entry =
      resolve_path ~opf_dir:(dirname_posix (normalize_zip_path base_path)) href
    in
    temp_image_for_entry entry
  in
  let image_token_for_href href =
    match image_path_for_href href with
    | Some p -> Some ("\n\001IMG:" ^ p ^ "\002\n")
    | None -> None
  in
  let signals = Markup.(parse_xml (string xml) |> signals |> to_list) in
  let paragraphs = ref [] in
  let in_p = ref false in
  let p_buf = Buffer.create 256 in
  let flush_p () =
    let text = Buffer.contents p_buf |> String.trim in
    if text <> "" then
      paragraphs := { p_text = text; p_tag = "p" } :: !paragraphs;
    Buffer.clear p_buf
  in
  let in_skip = ref 0 in
  List.iter (fun signal ->
    match signal with
    | `Start_element (("", tag), _) when tag = "script" || tag = "style" ->
        incr in_skip
    | `End_element when !in_skip > 0 ->
        decr in_skip
    | `Start_element (("", "p"), _) when !in_skip = 0 ->
        flush_p ();
        in_p := true
    | `Start_element ((_, tag), attrs)
      when !in_skip = 0 && !in_p && (tag = "img" || tag = "image") ->
        let src = ref None in
        List.iter (fun ((_, k), v) ->
          if !src = None && (k = "src" || k = "href" || k = "xlink:href") then
            src := Some (String.trim v)
        ) attrs;
        (match !src with
         | Some href ->
             (match image_token_for_href href with
              | Some tok -> Buffer.add_string p_buf tok
              | None -> ())
         | None -> ())
    | `End_element when !in_p ->
        flush_p ();
        in_p := false
    | `Text texts when !in_p && !in_skip = 0 ->
        List.iter (Buffer.add_string p_buf) texts
    | _ -> ()
  ) signals;
  flush_p ();
  (* 如果没有提取到 <p> 标签段落，回退到提取全部文本 *)
  if !paragraphs = [] then begin
    (* 记录文档顺序的文本/图片块；图片位于含文字的 <p> 内时视为行内字符图 *)
    let chunks : [ `Text of string | `Image of string * bool ref ] list ref =
      ref []
    in
    let add_text t =
      match !chunks with
      | `Text prev :: rest -> chunks := `Text (prev ^ t) :: rest
      | _ -> chunks := `Text t :: !chunks
    in
    let skip = ref 0 in
    let stack : string list ref = ref [] in
    let para_stack : (bool ref * bool ref list ref) list ref = ref [] in
    List.iter (fun signal ->
      match signal with
      | `Start_element ((_, tag), attrs) ->
          stack := tag :: !stack;
          if tag = "script" || tag = "style" then incr skip
          else if !skip = 0 && (tag = "img" || tag = "image") then begin
            let src = ref None in
            List.iter (fun ((_, k), v) ->
              if !src = None && (k = "src" || k = "href" || k = "xlink:href") then
                src := Some (String.trim v)
            ) attrs;
            match !src with
            | Some href ->
                (match image_path_for_href href with
                 | Some path ->
                     let inline_ref = ref false in
                     chunks := `Image (path, inline_ref) :: !chunks;
                     (match !para_stack with
                      | (_, imgs) :: _ -> imgs := inline_ref :: !imgs
                      | [] -> ())
                 | None -> ())
            | None -> ()
          end else if tag = "p" then
            para_stack := (ref false, ref []) :: !para_stack
      | `End_element ->
          (match !stack with
           | tag :: rest ->
               stack := rest;
               if tag = "script" || tag = "style" then decr skip
               else if tag = "p" then begin
                 match !para_stack with
                 | (seen, imgs) :: rest_p ->
                     if !seen then List.iter (fun r -> r := true) !imgs;
                     para_stack := rest_p
                 | [] -> ()
               end
           | [] -> ())
      | `Text texts when !skip = 0 ->
          List.iter (fun t ->
            add_text t;
            (match !para_stack with
             | (seen, _) :: _ -> if String.trim t <> "" then seen := true
             | [] -> ())
          ) texts
      | _ -> ()
    ) signals;
    let buf = Buffer.create 256 in
    List.iter (function
      | `Text t -> Buffer.add_string buf t
      | `Image (path, inline_ref) ->
          if !inline_ref then begin
            Buffer.add_string buf "\001IMGI:";
            Buffer.add_string buf path;
            Buffer.add_char buf '\002'
          end else begin
            Buffer.add_char buf '\n';
            Buffer.add_string buf "\001IMG:";
            Buffer.add_string buf path;
            Buffer.add_char buf '\002';
            Buffer.add_char buf '\n'
          end
    ) (List.rev !chunks);
    let text = Buffer.contents buf |> String.trim in
    if text <> "" then
      paragraphs := [{ p_text = text; p_tag = "p" }]
  end;
  List.rev !paragraphs

(** 字符串包含子串 *)
let contains_sub (s : string) (sub : string) : bool =
  let n = String.length s and m = String.length sub in
  if m = 0 then true
  else if m > n then false
  else
    let rec loop i =
      if i + m > n then false
      else if String.sub s i m = sub then true
      else loop (i + 1)
    in
    loop 0

let lower_trim (s : string) : string = String.lowercase_ascii (String.trim s)

let image_extension (path : string) : string option =
  let p = lower_trim (strip_fragment path) in
  let exts = [".jpg"; ".jpeg"; ".png"; ".gif"; ".bmp"; ".webp"; ".svg"] in
  List.find_opt (fun ext ->
    String.length p >= String.length ext
    && String.sub p (String.length p - String.length ext)
         (String.length ext) = ext) exts

let is_image_href (path : string) : bool =
  match image_extension path with Some ext -> ext <> ".svg" | None -> false

(** 从 XHTML/SVG 中提取第一个 <img src> 或 <image href/xlink:href> *)
let first_image_ref (xml : string) : string option =
  let res = ref None in
  (try
     let signals = Markup.(parse_xml (string xml) |> signals |> to_list) in
     List.iter (fun signal ->
       match signal with
       | `Start_element ((_, tag), attrs)
         when !res = None && (tag = "img" || tag = "image") ->
           List.iter (fun ((_, k), v) ->
             if !res = None && (k = "src" || k = "href" || k = "xlink:href") then
               res := Some (String.trim v)
           ) attrs
       | _ -> ()
     ) signals
   with _ -> ());
  !res

let has_prop_word (props : string) (word : string) : bool =
  List.mem word (String.split_on_char ' ' (String.trim props))

(* ── EPUB 解析 ── *)

(** 解析 EPUB 文件 *)
let parse (file_path : string) : (epub_data, string) result =
  try
    let t0 = Unix.gettimeofday () in
    (* 1. 打开 ZIP *)
    let zip = Zip.open_in file_path in
    Fun.protect ~finally:(fun () -> Zip.close_in zip) (fun () ->
      let t1 = Unix.gettimeofday () in
      Printf.eprintf "[EPUB] open zip: %.3fs\n%!" (t1 -. t0);
      (* 2. 读取 META-INF/container.xml *)
      let container_entry =
        try Zip.find_entry zip "META-INF/container.xml"
        with Not_found -> failwith "Invalid EPUB: missing META-INF/container.xml" in
      let container_xml = Zip.read_entry zip container_entry in
      let container_signals = Markup.(parse_xml (string container_xml) |> signals |> to_list) in

      (* 3. 提取 rootfile full-path *)
      let opf_path = ref None in
      List.iter (fun signal ->
        match signal with
        | `Start_element ((_, "rootfile"), attrs) ->
            List.iter (fun ((_, k), v) ->
              if k = "full-path" then opf_path := Some v
            ) attrs
        | _ -> ()
      ) container_signals;
      let opf_path = match !opf_path with
        | Some p -> normalize_zip_path p
        | None -> failwith "Invalid EPUB: no rootfile found in container.xml" in

      let t2 = Unix.gettimeofday () in
      Printf.eprintf "[EPUB] container: %.3fs (total %.3fs)\n%!" (t2 -. t1) (t2 -. t0);
      (* 4. 解析 .opf 获取元数据、manifest、spine *)
      let opf_entry =
        try Zip.find_entry zip opf_path
        with Not_found -> failwith (sprintf "Invalid EPUB: missing %s" opf_path) in
      let opf_dir = dirname_posix opf_path in
      let opf_xml = Zip.read_entry zip opf_entry in
      let opf_signals = Markup.(parse_xml (string opf_xml) |> signals |> to_list) in

      let title = ref "Unknown" in
      let author = ref "Unknown" in
      let in_metadata = ref false in
      let in_title = ref false in
      let in_creator = ref false in
      let spine_items = ref [] in  (* idref 列表，按顺序 *)
      let manifest = Hashtbl.create 32 in  (* id → href *)
      let manifest_props = Hashtbl.create 32 in  (* id → properties *)
      let manifest_entries = ref [] in  (* (id, href, media_type, properties) *)
      let meta_cover_id = ref None in
      let guide_cover_href = ref None in
      let ncx_id = ref None in  (* spine 的 toc 属性 *)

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
        | `Start_element ((_, "creator"), _) when !in_metadata ->
            in_creator := true
        | `End_element when !in_creator -> in_creator := false
        | `Text texts when !in_creator ->
            author := String.concat "" texts
        (* 封面信息：<meta name="cover" content="id"/> *)
        | `Start_element ((_, "meta"), attrs) ->
            let mname = ref None and mcontent = ref None in
            List.iter (fun ((_, k), v) ->
              if k = "name" then mname := Some v;
              if k = "content" then mcontent := Some v
            ) attrs;
            (match !mname, !mcontent with
             | Some n, Some c
               when String.lowercase_ascii (String.trim n) = "cover" ->
                 meta_cover_id := Some (String.trim c)
             | _ -> ())
        (* EPUB2 guide 里的封面页引用 *)
        | `Start_element ((_, "reference"), attrs) ->
            let rtype = ref None and rhref = ref None in
            List.iter (fun ((_, k), v) ->
              if k = "type" then rtype := Some v;
              if k = "href" then rhref := Some v
            ) attrs;
            (match !rtype, !rhref with
             | Some t, Some h
               when String.lowercase_ascii (String.trim t) = "cover" ->
                 guide_cover_href := Some (String.trim h)
             | _ -> ())
        (* manifest: id → href + properties *)
        | `Start_element ((_, "item"), attrs) ->
            let id = ref None in
            let href = ref None in
            let props = ref "" in
            let media_type = ref "" in
            List.iter (fun ((_, k), v) ->
              if k = "id" then id := Some v;
              if k = "href" then href := Some v;
              if k = "properties" then props := v;
              if k = "media-type" then media_type := v
            ) attrs;
            (match !id, !href with
             | Some i, Some h ->
                 Hashtbl.add manifest i h;
                 if !props <> "" then Hashtbl.add manifest_props i !props;
                 manifest_entries :=
                   (i, h, !media_type, !props) :: !manifest_entries
             | _ -> ())
        (* spine: 阅读顺序 *)
        | `Start_element ((_, "spine"), attrs) ->
            List.iter (fun ((_, k), v) ->
              if k = "toc" then ncx_id := Some v
            ) attrs
        | `Start_element ((_, "itemref"), attrs) ->
            List.iter (fun ((_, k), v) ->
              if k = "idref" then spine_items := v :: !spine_items
            ) attrs
        | _ -> ()
      ) opf_signals;

      let spine_items = List.rev !spine_items in

      let t3 = Unix.gettimeofday () in
      Printf.eprintf "[EPUB] opf parse: %.3fs (total %.3fs)\n%!" (t3 -. t2) (t3 -. t0);
      (* 5. 解析 NCX（EPUB 2）或 NAV（EPUB 3）获取真实章节目录 *)
      let toc_entries : (string * string * int) list ref = ref [] in

      (* 5a. 先尝试 NAV（EPUB 3） *)
      (try
         let nav_id = Hashtbl.fold (fun id props acc ->
           if String.lowercase_ascii props |> fun s ->
              try String.index s 'n' >= 0 with Not_found -> false then
             Some id  (* properties contains "nav" *)
           else acc
         ) manifest_props None in
         match nav_id with
         | Some id ->
             (match Hashtbl.find_opt manifest id with
              | Some href ->
                  let nav_path = resolve_path ~opf_dir href in
                  let nav_dir = dirname_posix nav_path in
                  let nav_entry = Zip.find_entry zip nav_path in
                  let nav_xml = Zip.read_entry zip nav_entry in
                  let entries = parse_nav nav_xml in
                  if entries <> [] then
                    toc_entries := List.map (fun (t, h) ->
                      (t, resolve_path ~opf_dir:nav_dir h, 0)
                    ) entries
              | None -> ())
         | None -> ()
       with _ -> ());

      (* 5b. 如果没有 NAV，尝试 NCX（EPUB 2） *)
      if !toc_entries = [] then
        (try
           let ncx_href = match !ncx_id with
             | Some id -> Hashtbl.find_opt manifest id
             | None ->
                 (* 没找到 toc 属性，直接在 manifest 里搜 .ncx 文件 *)
                 Hashtbl.fold (fun _ href acc ->
                   match acc with
                   | Some _ -> acc
                   | None ->
                       if Filename.check_suffix (String.lowercase_ascii href) ".ncx" then
                         Some href
                       else None
                 ) manifest None
           in
           match ncx_href with
           | Some href ->
               let ncx_path = resolve_path ~opf_dir href in
               let ncx_dir = dirname_posix ncx_path in
               let ncx_entry = Zip.find_entry zip ncx_path in
               let ncx_xml = Zip.read_entry zip ncx_entry in
               let entries = parse_ncx ncx_xml in
               toc_entries := List.map (fun e ->
                 (e.ncx_title, resolve_path ~opf_dir:ncx_dir e.ncx_src, e.ncx_depth)
               ) entries
           | None -> ()
         with _ -> ());

      let t4 = Unix.gettimeofday () in
      Printf.eprintf "[EPUB] toc (NCX/NAV): %.3fs (total %.3fs)\n%!" (t4 -. t3) (t4 -. t0);
      (* 6. 构建 spine 文件路径列表 *)
      let spine_paths = List.map (fun idref ->
        match Hashtbl.find_opt manifest idref with
        | Some href -> (idref, resolve_path ~opf_dir href)
        | None -> (idref, idref)  (* fallback *)
      ) spine_items in

      (* 6b. 检测封面图片：EPUB3 cover-image / EPUB2 meta cover / guide / 首个含图页面 *)
      let read_zip_entry_opt path =
        try Some (Zip.read_entry zip (Zip.find_entry zip path)) with _ -> None
      in
      let resolve_from base_path href =
        resolve_path ~opf_dir:(dirname_posix (normalize_zip_path base_path)) href
      in
      let normalize_cmp p = String.lowercase_ascii (normalize_zip_path p) in
      let manifest_list = List.rev !manifest_entries in
      let cover_href_opt = ref None in
      let cover_xhtml_path = ref None in
      (* EPUB3 manifest properties="cover-image" *)
      (match List.find_opt (fun (_, _, _, props) ->
           has_prop_word props "cover-image") manifest_list with
       | Some (_, href, _, _) -> cover_href_opt := Some (resolve_path ~opf_dir href)
       | None -> ());
      (* EPUB2 <meta name="cover" content="id"/> *)
      (if !cover_href_opt = None then
         match !meta_cover_id with
         | Some id ->
             (match List.find_opt (fun (mid, _, _, _) -> mid = id) manifest_list with
              | Some (_, href, _, _) ->
                  cover_href_opt := Some (resolve_path ~opf_dir href)
              | None -> ())
         | None -> ());
      (* EPUB2 guide <reference type="cover" .../> *)
      (if !cover_href_opt = None then
         match !guide_cover_href with
         | Some href ->
             let path = resolve_path ~opf_dir href in
             if is_image_href path then cover_href_opt := Some path
             else begin
               cover_xhtml_path := Some path;
               match read_zip_entry_opt path with
               | Some xml ->
                   (match first_image_ref xml with
                    | Some img ->
                        cover_href_opt := Some (resolve_from path img)
                    | None -> ())
               | None -> ()
             end
         | None -> ());
      (* manifest 中 id/href 含 cover 的图片 *)
      (if !cover_href_opt = None then
         match List.find_opt (fun (id, href, mt, _) ->
             let is_img =
               (String.length mt >= 6
                && String.sub (String.lowercase_ascii mt) 0 6 = "image/")
               || image_extension href <> None
             in
             is_img
             && (contains_sub (String.lowercase_ascii href) "cover"
                 || contains_sub (String.lowercase_ascii id) "cover")
           ) manifest_list with
         | Some (_, href, _, _) -> cover_href_opt := Some (resolve_path ~opf_dir href)
         | None -> ());
      (* 找到引用封面图片的 spine XHTML 页面 *)
      (match !cover_href_opt with
       | Some img_path when !cover_xhtml_path = None ->
           let target = normalize_cmp img_path in
           let found = ref None in
           List.iter (fun (_, spath) ->
             if !found = None then
               match read_zip_entry_opt spath with
               | Some xml ->
                   (match first_image_ref xml with
                    | Some src when normalize_cmp (resolve_from spath src) = target ->
                        found := Some spath
                    | _ -> ())
               | None -> ()
           ) spine_paths;
           cover_xhtml_path := !found
       | _ -> ());
      (* 最后回退：仅文件名含 cover 的页面，或首个 spine 页面且几乎无文字
         （纯封面图页）才视为封面，避免把正文插图误当封面隐藏正文 *)
      let xml_text_len xml =
        let total = ref 0 in
        (try
           let signals = Markup.(parse_xml (string xml) |> signals |> to_list) in
           List.iter (function
             | `Text texts -> List.iter (fun t -> total := !total + String.length (String.trim t)) texts
             | _ -> ()) signals
         with _ -> ());
        !total
      in
      (if !cover_href_opt = None then
         List.iteri (fun idx (_, spath) ->
           if !cover_href_opt = None then
             let name_has_cover = contains_sub (String.lowercase_ascii spath) "cover" in
             if name_has_cover || idx = 0 then
               match read_zip_entry_opt spath with
               | Some xml ->
                   let short_page = xml_text_len xml <= 60 in
                   if name_has_cover || short_page then
                     (match first_image_ref xml with
                      | Some src ->
                          cover_xhtml_path := Some spath;
                          cover_href_opt := Some (resolve_from spath src)
                      | None -> ())
               | None -> ()
         ) spine_paths);
      let cover_image =
        match !cover_href_opt with
        | None -> None
        | Some img_path ->
            let path = normalize_zip_path img_path in
            (match image_extension path with
             | Some ".svg" ->
                 (* SVG 包装封面：读取其中内嵌的位图 *)
                 (match read_zip_entry_opt path with
                  | Some svg ->
                      (match first_image_ref svg with
                       | Some inner ->
                           let inner_path = resolve_from path inner in
                           (match image_extension inner_path,
                                  read_zip_entry_opt inner_path with
                            | Some ext, Some data when ext <> ".svg" -> Some (ext, data)
                            | _ -> None)
                       | None -> None)
                  | None -> None)
             | Some ext ->
                 (match read_zip_entry_opt path with
                  | Some data -> Some (ext, data)
                  | None -> None)
             | None -> None)
      in
      let cover_spine_idx =
        match !cover_xhtml_path with
        | Some cpath ->
            let target = normalize_cmp cpath in
            let rec find i = function
              | [] -> None
              | (_, sp) :: rest ->
                  if normalize_cmp sp = target then Some i
                  else find (i + 1) rest
            in
            find 0 spine_paths
        | None -> None
      in

      let t5 = Unix.gettimeofday () in
      (* 7. 按 NCX/NAV 章节组织段落 *)
      let chapters, total_chars =
        match !toc_entries with
        | [] ->
            (* 无 NCX/NAV，回退到 spine 逐文件提取标题 *)
            let total_chars = ref 0 in
            let chapters = List.mapi (fun i (_, spath) ->
              let ch_title = ref (sprintf "Chapter %d" (i + 1)) in
              let paragraphs = ref [] in
              (try
                 let ch_entry = Zip.find_entry zip spath in
                 let ch_xml = Zip.read_entry zip ch_entry in
                 let signals = Markup.(parse_xml (string ch_xml) |> signals |> to_list) in
                 (* 找第一个 h1/h2/h3 当标题 *)
                 let in_h = ref None in
                 List.iter (fun signal ->
                   match signal with
                   | `Start_element ((_, tag), _) when tag = "h1" || tag = "h2" || tag = "h3" ->
                       in_h := Some tag
                   | `End_element when !in_h <> None -> in_h := None
                   | `Text texts when !in_h <> None ->
                       let t = String.concat "" texts |> String.trim in
                       if t <> "" && !ch_title = sprintf "Chapter %d" (i + 1) then
                         ch_title := t
                   | _ -> ()
                 ) signals;
                 paragraphs := extract_paragraphs ~zip ~base_path:spath ch_xml;
                 List.iter (fun p -> total_chars := !total_chars + String.length p.p_text) !paragraphs
               with Not_found ->
                 eprintf "[EPUB] Warning: spine item not found: %s\n%!" spath);
              { c_title = !ch_title; c_paragraphs = !paragraphs; c_depth = 0;
                c_is_cover = (match cover_spine_idx with Some ci -> ci = i | None -> false) }
            ) spine_paths in
            chapters, !total_chars
        | toc_entries ->
            (* 有 NCX/NAV：按章节组织段落 *)
            let toc_with_pos = List.filter_map (fun (title, tpath, depth) ->
              let rec find_pos i = function
                | [] ->
                    let tbase = Filename.basename tpath in
                    let rec find_by_name j = function
                      | [] -> None
                      | (_, spath) :: rest ->
                          if Filename.basename spath = tbase then Some (j, title, depth)
                          else find_by_name (j + 1) rest
                    in
                    find_by_name 0 spine_paths
                | (_, spath) :: rest ->
                    if tpath = spath then Some (i, title, depth)
                    else if String.length spath > String.length tpath
                         && String.sub spath 0 (String.length tpath) = tpath then
                      Some (i, title, depth)
                    else find_pos (i + 1) rest
              in
              find_pos 0 spine_paths
            ) toc_entries in
            let toc_sorted = List.sort (fun (a, _, _) (b, _, _) -> compare a b) toc_with_pos in
            (* 去重：多个 TOC 条目对应同一 spine 位置时，保留最后一个（最具体的/叶子节点） *)
            let rec dedup = function
              | [] -> []
              | [x] -> [x]
              | ((p1, _, _)) :: ((p2, _, _) as x2) :: rest when p1 = p2 ->
                  dedup (x2 :: rest)
              | x :: rest -> x :: dedup rest
            in
            let toc_sorted = dedup toc_sorted in
            (* 如果 TOC 条目无法匹配到 spine，回退到 spine 逐文件提取 *)
            if toc_sorted = [] then begin
              let total_chars = ref 0 in
              let chapters = List.mapi (fun i (_, spath) ->
                let ch_title = ref (sprintf "Chapter %d" (i + 1)) in
                let paragraphs = ref [] in
                (try
                   let ch_entry = Zip.find_entry zip spath in
                   let ch_xml = Zip.read_entry zip ch_entry in
                   let signals = Markup.(parse_xml (string ch_xml) |> signals |> to_list) in
                   let in_h = ref None in
                   List.iter (fun signal ->
                     match signal with
                     | `Start_element ((_, tag), _) when tag = "h1" || tag = "h2" || tag = "h3" ->
                         in_h := Some tag
                     | `End_element when !in_h <> None -> in_h := None
                     | `Text texts when !in_h <> None ->
                         let t = String.concat "" texts |> String.trim in
                         if t <> "" && !ch_title = sprintf "Chapter %d" (i + 1) then
                           ch_title := t
                     | _ -> ()
                   ) signals;
                   paragraphs := extract_paragraphs ~zip ~base_path:spath ch_xml;
                   List.iter (fun p -> total_chars := !total_chars + String.length p.p_text) !paragraphs
                 with Not_found ->
                   eprintf "[EPUB] Warning: spine item not found: %s\n%!" spath);
                { c_title = !ch_title; c_paragraphs = !paragraphs; c_depth = 0;
                  c_is_cover = (match cover_spine_idx with Some ci -> ci = i | None -> false) }
              ) spine_paths in
              chapters, !total_chars
            end else begin
            let total_chars = ref 0 in
            let chapters = ref [] in
            let pending = ref [] in
            let cur_title = ref "" in
            let cur_depth = ref 0 in
            let cur_is_cover = ref false in
            let toc_arr = Array.of_list toc_sorted in
            let toc_idx = ref 0 in
            let started = ref false in
            List.iteri (fun spine_idx (_, spath) ->
              (if !toc_idx < Array.length toc_arr then
                 let (toc_spine_idx, next_title, next_depth) = toc_arr.(!toc_idx) in
                 if spine_idx = toc_spine_idx then begin
                   (if !pending <> [] then
                      chapters := { c_title = !cur_title; c_paragraphs = List.rev !pending;
                                    c_depth = !cur_depth; c_is_cover = !cur_is_cover }
                        :: !chapters);
                   pending := [];
                   cur_title := next_title;
                   cur_depth := next_depth;
                   cur_is_cover :=
                     (match cover_spine_idx with Some ci -> ci = spine_idx | None -> false);
                   started := true;
                   incr toc_idx
                 end
              );
              if !started then begin
                (if (match cover_spine_idx with Some ci -> ci = spine_idx | None -> false)
                 then cur_is_cover := true);
                (try
                   let ch_entry = Zip.find_entry zip spath in
                   let ch_xml = Zip.read_entry zip ch_entry in
                   let paras = extract_paragraphs ~zip ~base_path:spath ch_xml in
                   List.iter (fun p -> total_chars := !total_chars + String.length p.p_text) paras;
                   pending := List.rev_append paras !pending
                 with Not_found -> ())
              end
            ) spine_paths;
            (if !pending <> [] then
               chapters := { c_title = !cur_title; c_paragraphs = List.rev !pending;
                             c_depth = !cur_depth; c_is_cover = !cur_is_cover } :: !chapters
            );
            List.rev !chapters, !total_chars
            end
      in

      (* 若 spine 中没有匹配到封面章节，按标题/内容「封面/Cover」标记封面章节 *)
      let chapters =
        if cover_image = None || List.exists (fun c -> c.c_is_cover) chapters then
          chapters
        else
          let looks_like_cover (c : chapter) =
            let t = lower_trim c.c_title in
            if contains_sub t "封面" || contains_sub t "cover" then true
            else
              let body = lower_trim (String.concat " " (List.map (fun p -> p.p_text) c.c_paragraphs)) in
              String.length body <= 30
              && (contains_sub body "封面" || contains_sub body "cover")
          in
          let marked = ref false in
          List.map (fun c ->
            if (not !marked) && looks_like_cover c then begin
              marked := true;
              { c with c_is_cover = true }
            end else c
          ) chapters
      in

      let t6 = Unix.gettimeofday () in
      Printf.eprintf "[EPUB] extract chapters: %.3fs (total %.3fs)
%!" (t6 -. t5) (t6 -. t0);

      let data = {
        title = !title;
        author = !author;
        chapters;
        total_chars;
        cover_image;
      } in
      Ok data)
  with
  | Failure msg -> Error msg
  | exn -> Error (Printexc.to_string exn)
