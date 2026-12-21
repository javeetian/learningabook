(** RTF / Rich Text Format 解析器。 *)

open Book_format

(* ── 基础工具 ── *)

let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\012'

let is_letter c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

let hex_value c =
  if c >= '0' && c <= '9' then Char.code c - 48
  else if c >= 'a' && c <= 'f' then Char.code c - 97 + 10
  else if c >= 'A' && c <= 'F' then Char.code c - 65 + 10
  else -1

let collapse_spaces (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let last_space = ref true in
  String.iter (fun c ->
    if is_space c then begin
      if not !last_space && Buffer.length buf > 0 then Buffer.add_char buf ' ';
      last_space := true
    end else begin
      Buffer.add_char buf c;
      last_space := false
    end
  ) s;
  let out = Buffer.contents buf in
  let n = String.length out in
  if n > 0 && out.[n - 1] = ' ' then String.sub out 0 (n - 1) else out

let utf8_char_length c =
  if c < 0x80 then 1
  else if c < 0xE0 then 2
  else if c < 0xF0 then 3
  else 4

let truncate_utf8_chars (s : string) (max_chars : int) : string =
  let n = String.length s in
  let i = ref 0 and count = ref 0 in
  while !i < n && !count < max_chars do
    let len = utf8_char_length (Char.code s.[!i]) in
    i := min n (!i + max 1 len);
    incr count
  done;
  if !i >= n then s else String.sub s 0 !i ^ "…"

let sanitize_plain_title (s : string) : string =
  let buf = Buffer.create (String.length s) in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if c = '\001' then begin
      let j = ref (!i + 1) in
      while !j < n && s.[!j] <> '\002' do incr j done;
      i := if !j < n then !j + 1 else n;
      Buffer.add_char buf ' '
    end else begin
      let code = Char.code c in
      if code >= 32 || c = '\t' then Buffer.add_char buf c
      else Buffer.add_char buf ' ';
      incr i
    end
  done;
  collapse_spaces (Buffer.contents buf)

let temp_image_file (bytes : string) (ext : string) : string option =
  try
    let path =
      Filename.concat (Filename.get_temp_dir_name ())
        ("learningabook_img_" ^ Digest.to_hex (Digest.string bytes) ^ ext)
    in
    if not (Sys.file_exists path) then begin
      let oc = open_out_bin path in
      output_string oc bytes;
      close_out oc
    end;
    Some path
  with _ -> None

let inline_image_prefix = "\001IMGI:"
let block_image_prefix = "\001IMG:"

let only_inline_images (s : string) : string list option =
  let n = String.length s in
  let plen = String.length inline_image_prefix in
  let rec loop pos acc =
    if pos >= n then
      if acc = [] then None else Some (List.rev acc)
    else
      let c = s.[pos] in
      if is_space c then loop (pos + 1) acc
      else if pos + plen <= n
              && String.sub s pos plen = inline_image_prefix then begin
        match String.index_from_opt s (pos + plen) '\002' with
        | Some j ->
            let path = String.sub s (pos + plen) (j - pos - plen) in
            if path = "" then None else loop (j + 1) (path :: acc)
        | None -> None
      end else None
  in
  loop 0 []

let normalize_rtf_text (s : string) : string =
  let n = String.length s in
  let buf = Buffer.create n in
  let last_space = ref true in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    if c = '\001' then begin
      let j = ref (!i + 1) in
      while !j < n && s.[!j] <> '\002' do incr j done;
      let end_pos = if !j < n then !j + 1 else n in
      Buffer.add_substring buf s !i (end_pos - !i);
      last_space := false;
      i := end_pos
    end else if is_space c then begin
      if not !last_space && Buffer.length buf > 0 then Buffer.add_char buf ' ';
      last_space := true;
      incr i
    end else begin
      Buffer.add_char buf c;
      last_space := false;
      incr i
    end
  done;
  let out = Buffer.contents buf in
  let len = String.length out in
  if len > 0 && out.[len - 1] = ' ' then String.sub out 0 (len - 1) else out

let has_meaningful_meta (s : string) : bool =
  let s = collapse_spaces s in
  let meaningful = ref false in
  let questions = ref 0 in
  String.iter (fun c ->
    if c = '?' then incr questions
    else if c <> ' ' && c <> '\255' then meaningful := true
  ) s;
  !meaningful && not (!questions >= 4 && !questions * 3 >= String.length s)

(* ── 字符集与代码页 ── *)

let codepage_of_charset = function
  | 0 -> 1252
  | 128 -> 932
  | 129 -> 949
  | 134 -> 936
  | 136 -> 950
  | 161 -> 1253
  | 162 -> 1254
  | 163 -> 1258
  | 177 -> 1255
  | 178 -> 1256
  | 186 -> 1257
  | 204 -> 1251
  | 222 -> 874
  | 238 -> 1250
  | 255 -> 437
  | _ -> 1252

(* ── RTF 状态 ── *)

type dest = Normal | Skip | Fonttbl | Info | Pict

type rtf_state = {
  dest : dest;
  info_field : int;  (* 0 none, 1 title, 2 author *)
  uc : int;          (* \ucN：\uN 后的回退字符数量 *)
  ansicpg : int;
  font_cp : int;     (* 0 表示使用 ansicpg *)
  para_style : int;
  outline : int;     (* -1 表示未设置 *)
  after_star : bool;
}

let initial_state = {
  dest = Normal;
  info_field = 0;
  uc = 1;
  ansicpg = 1252;
  font_cp = 0;
  para_style = 0;
  outline = -1;
  after_star = false;
}

let target_of_state (s : rtf_state) : int =
  if s.dest = Normal then 0
  else if s.dest = Info then
    if s.info_field = 1 then 1
    else if s.info_field = 2 then 2
    else -1
  else -1

let current_codepage (s : rtf_state) : int =
  if s.font_cp > 0 then s.font_cp else s.ansicpg

let heading_level (s : rtf_state) : int =
  if s.outline >= 0 && s.outline <= 8 then s.outline + 1
  else if s.para_style >= 1 && s.para_style <= 6 then s.para_style
  else 0

let skip_destinations = [
  "colortbl"; "stylesheet"; "listtable"; "listoverridetable"; "revtbl";
  "rsidtbl"; "generator"; "filetbl"; "datastore"; "themedata";
  "colorschememapping"; "latentstyles"; "xmlnstbl"; "pgdsctbl";
  "object"; "objdata"; "nonshppict"; "fldinst"; "header"; "headerl";
  "headerr"; "footer"; "footerl"; "footerr"; "footnote"; "annotation";
  "atnid"; "atnauthor"; "pn"; "pntext"; "listtext"; "mmathPr"; "mmath";
  "blipuid"; "sp"; "shpinst"; "oldcprops"; "oldpprops"; "oldsprops";
  "oldtprops"; "bkmkstart"; "bkmkend";
]

let info_other_fields = [
  "subject"; "keywords"; "comment"; "doccomm"; "operator"; "company";
  "category"; "manager"; "hlinkbase"; "creatim"; "revtim"; "printim";
  "buptim"; "version"; "edmins"; "nofpages"; "nofwords"; "nofchars";
  "id"; "vern"; "nofcharsws";
]

let parse (path : string) : (document, string) result =
  try
    let ic = open_in_bin path in
    let data =
      Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
        really_input_string ic (in_channel_length ic))
    in
    let n = String.length data in
    let start =
      if n >= 3 && data.[0] = '\xef' && data.[1] = '\xbb' && data.[2] = '\xbf'
      then 3 else 0
    in
    let prefix_ok =
      start + 5 <= n && String.sub data start 5 = "{\\rtf"
    in
    if not prefix_ok then Error "Not an RTF document (missing {\\rtf header)"
    else begin
      let st = ref initial_state in
      let stack : rtf_state list ref = ref [] in
      let blocks : (int * string) list ref = ref [] in
      let par_buf = Buffer.create 512 in
      let info_title_buf = Buffer.create 64 in
      let info_author_buf = Buffer.create 64 in
      let pending_buf = Buffer.create 32 in
      let pending_cp = ref 0 in
      let pending_target = ref (-1) in
      let uc_skip = ref 0 in
      let pending_high = ref None in
      let font_cp_by_font : (int, int) Hashtbl.t = Hashtbl.create 16 in
      let font_entry_id = ref (-1) in
      let pict_buf = Buffer.create 4096 in
      let pict_ext : string option ref = ref None in
      let pict_nibble = ref (-1) in
      let table_active = ref false in
      let table_cells : string list ref = ref [] in
      let table_parts : string list ref = ref [] in
      let append_target target s =
        match target with
        | 0 -> Buffer.add_string par_buf s
        | 1 -> Buffer.add_string info_title_buf s
        | 2 -> Buffer.add_string info_author_buf s
        | _ -> ()
      in
      let append_char_target target c =
        match target with
        | 0 -> Buffer.add_char par_buf c
        | 1 -> Buffer.add_char info_title_buf c
        | 2 -> Buffer.add_char info_author_buf c
        | _ -> ()
      in
      let flush_pending () =
        if Buffer.length pending_buf > 0 then begin
          let bytes = Buffer.contents pending_buf in
          Buffer.clear pending_buf;
          let cp = if !pending_cp > 0 then !pending_cp else 1252 in
          let target = !pending_target in
          let text = Rtf_encoding.decode_bytes cp bytes in
          append_target target text;
          pending_cp := 0;
          pending_target := -1
        end
      in
      let add_byte target cp byte =
        if target >= 0 then begin
          if Buffer.length pending_buf > 0
             && (!pending_target <> target || !pending_cp <> cp) then
            flush_pending ();
          if Buffer.length pending_buf = 0 then begin
            pending_cp := cp;
            pending_target := target
          end;
          Buffer.add_char pending_buf (Char.chr (byte land 0xff))
        end
      in
      let utf8_string_of_cp cp =
        let b = Buffer.create 4 in
        Rtf_encoding.utf8_add b cp;
        Buffer.contents b
      in
      let emit_unicode target cp =
        if cp >= 0xD800 && cp <= 0xDBFF then pending_high := Some cp
        else if cp >= 0xDC00 && cp <= 0xDFFF then begin
          match !pending_high with
          | Some hi ->
              pending_high := None;
              let full = 0x10000 + ((hi - 0xD800) lsl 10) + (cp - 0xDC00) in
              append_target target (utf8_string_of_cp full)
          | None -> ()
        end else begin
          (match !pending_high with
           | Some hi ->
               pending_high := None;
               append_target target (utf8_string_of_cp hi)
           | None -> ());
          append_target target (utf8_string_of_cp cp)
        end
      in
      let emit_paragraph_text ~(hlevel : int) (text : string) =
        let text = normalize_rtf_text text in
        if text <> "" then begin
          match only_inline_images text with
          | Some paths when paths <> [] ->
              List.iter (fun p ->
                blocks := (0, block_image_prefix ^ p ^ "\002") :: !blocks
              ) paths
          | _ -> blocks := (hlevel, text) :: !blocks
        end
      in
      let flush_par (s : rtf_state) =
        flush_pending ();
        if s.dest = Normal then begin
          let raw = Buffer.contents par_buf in
          Buffer.clear par_buf;
          let text = normalize_rtf_text raw in
          if text <> "" then begin
            if !table_active then
              table_parts := text :: !table_parts
            else
              emit_paragraph_text ~hlevel:(heading_level s) text
          end
        end
      in
      let end_cell (s : rtf_state) =
        flush_pending ();
        if s.dest = Normal then begin
          let raw = Buffer.contents par_buf in
          Buffer.clear par_buf;
          let text = normalize_rtf_text raw in
          if text <> "" then table_parts := text :: !table_parts;
          let cell = String.concat " " (List.rev !table_parts) in
          table_cells := cell :: !table_cells;
          table_parts := [];
          table_active := true
        end
      in
      let end_row (s : rtf_state) =
        flush_pending ();
        if s.dest = Normal then begin
          let raw = Buffer.contents par_buf in
          Buffer.clear par_buf;
          let text = normalize_rtf_text raw in
          if text <> "" then table_parts := text :: !table_parts;
          let pending_cell = String.concat " " (List.rev !table_parts) in
          if pending_cell <> "" then table_cells := pending_cell :: !table_cells;
          table_parts := [];
          let cells =
            List.rev !table_cells |> List.filter (fun c -> c <> "")
          in
          if cells <> [] then
            blocks := (0, String.concat "  " cells) :: !blocks;
          table_cells := [];
          table_parts := [];
          table_active := false
        end
      in
      let finalize_pict (outer : rtf_state) =
        (match !pict_ext with
         | Some ext when Buffer.length pict_buf > 0 ->
             let bytes = Buffer.contents pict_buf in
             (match temp_image_file bytes ext with
              | Some img_path ->
                  let target = target_of_state outer in
                  if target >= 0 then begin
                    flush_pending ();
                    append_target target (inline_image_prefix ^ img_path ^ "\002")
                  end
              | None -> ())
         | _ -> ());
        pict_ext := None;
        Buffer.clear pict_buf;
        pict_nibble := -1
      in
      let handle_unicode (s : rtf_state) (param : int option) =
        flush_pending ();
        let target = target_of_state s in
        if target >= 0 then begin
          match param with
          | Some v ->
              let v = if v < 0 then v + 65536 else v in
              emit_unicode target (v land 0xffff);
              uc_skip := max 0 s.uc
          | None -> ()
        end
      in
      let handle_control (name : string) (param : int option) =
        uc_skip := 0;
        let s = !st in
        if s.after_star then begin
          if name = "shppict" || name = "pict" then
            st := { s with after_star = false }
          else
            st := { s with after_star = false; dest = Skip }
        end;
        let s = !st in
        match s.dest with
        | Skip -> ()
        | Fonttbl ->
            (match name, param with
             | "f", Some v -> font_entry_id := v
             | "fcharset", Some v ->
                 if !font_entry_id >= 0 then
                   Hashtbl.replace font_cp_by_font !font_entry_id
                     (codepage_of_charset v)
             | _ -> ())
        | Pict ->
            (match name with
             | "jpegblip" -> pict_ext := Some ".jpg"
             | "pngblip" -> pict_ext := Some ".png"
             | "emfblip" -> pict_ext := Some ".emf"
             | "wmetafile" -> pict_ext := Some ".wmf"
             | "macpict" -> pict_ext := Some ".pict"
             | _ -> ())
        | Info ->
            if name = "title" then st := { s with info_field = 1 }
            else if name = "author" then st := { s with info_field = 2 }
            else if List.mem name info_other_fields then
              st := { s with info_field = 0 }
            else if name = "u" then handle_unicode s param
            else if name = "uc" then
              (match param with
               | Some v when v >= 0 -> st := { s with uc = v }
               | _ -> ())
            else if name = "ansicpg" then
              (match param with
               | Some v when v > 0 -> st := { s with ansicpg = v }
               | _ -> ())
            else ()
        | Normal ->
            if name = "fonttbl" then
              st := { s with dest = Fonttbl }
            else if name = "info" then
              st := { s with dest = Info; info_field = 0 }
            else if name = "pict" then begin
              st := { s with dest = Pict };
              pict_ext := None;
              Buffer.clear pict_buf;
              pict_nibble := -1
            end else if name = "shppict" then ()
            else if List.mem name skip_destinations then
              st := { s with dest = Skip }
            else if name = "pard" then
              st := { s with para_style = 0; outline = -1 }
            else if name = "s" then
              (match param with
               | Some v when v >= 0 -> st := { s with para_style = v }
               | _ -> ())
            else if name = "outlinelevel" then
              (match param with
               | Some v when v >= 0 && v <= 8 -> st := { s with outline = v }
               | _ -> st := { s with outline = -1 })
            else if name = "uc" then
              (match param with
               | Some v when v >= 0 -> st := { s with uc = v }
               | _ -> ())
            else if name = "ansicpg" then
              (match param with
               | Some v when v > 0 -> st := { s with ansicpg = v }
               | _ -> ())
            else if name = "f" then
              (match param with
               | Some fid ->
                   let cp =
                     match Hashtbl.find_opt font_cp_by_font fid with
                     | Some cp -> cp
                     | None -> 0
                   in
                   st := { s with font_cp = cp }
               | None -> ())
            else if name = "u" then handle_unicode s param
            else if name = "par" then flush_par s
            else if name = "line" then
              append_target (target_of_state s) " "
            else if name = "page" || name = "sect" then flush_par s
            else if name = "tab" then begin
              let target = target_of_state s in
              append_target target " "
            end
            else if name = "emdash" then append_target (target_of_state s) "—"
            else if name = "endash" then append_target (target_of_state s) "–"
            else if name = "lquote" then append_target (target_of_state s) "‘"
            else if name = "rquote" then append_target (target_of_state s) "’"
            else if name = "ldblquote" then append_target (target_of_state s) "“"
            else if name = "rdblquote" then append_target (target_of_state s) "”"
            else if name = "bullet" then append_target (target_of_state s) "•"
            else if name = "emspace" || name = "enspace" || name = "qmspace"
            then append_target (target_of_state s) " "
            else if name = "trowd" then begin
              table_active := true;
              table_cells := [];
              table_parts := []
            end else if name = "intbl" then begin
              if not !table_active then begin
                table_active := true;
                table_cells := [];
                table_parts := []
              end
            end else if name = "cell" then end_cell s
            else if name = "row" then end_row s
            else ()
      in
      let i = ref start in
      while !i < n do
        let c = data.[!i] in
        if c = '{' then begin
          flush_pending ();
          stack := !st :: !stack;
          incr i
        end else if c = '}' then begin
          flush_pending ();
          let finishing = !st in
          if finishing.dest = Pict then begin
            let is_pict_root =
              match !stack with
              | prev :: _ -> prev.dest <> Pict
              | [] -> true
            in
            if is_pict_root then
              let outer =
                match !stack with prev :: _ -> prev | [] -> initial_state
              in
              finalize_pict outer
          end;
          (match !stack with
           | prev :: rest -> st := prev; stack := rest
           | [] -> ());
          incr i
        end else if c = '\\' then begin
          if !i + 1 >= n then incr i
          else begin
            let c2 = data.[!i + 1] in
            if is_letter c2 then begin
              let j = ref (!i + 1) in
              let name_buf = Buffer.create 16 in
              while !j < n && is_letter data.[!j] do
                Buffer.add_char name_buf (Char.lowercase_ascii data.[!j]);
                incr j
              done;
              let name = Buffer.contents name_buf in
              let param =
                if !j < n && (data.[!j] = '-' || (data.[!j] >= '0' && data.[!j] <= '9'))
                then begin
                  let k = ref !j in
                  let neg = data.[!k] = '-' in
                  if neg then incr k;
                  let start_d = !k in
                  while !k < n && data.[!k] >= '0' && data.[!k] <= '9' do
                    incr k
                  done;
                  if !k > start_d then begin
                    let v =
                      try int_of_string (String.sub data !j (!k - !j)) with _ -> 0
                    in
                    j := !k;
                    Some v
                  end else None
                end else None
              in
              if !j < n && data.[!j] = ' ' then incr j;
              i := !j;
              if name = "bin" then begin
                (* \binN: 后续 N 字节为二进制数据，不按 RTF 源码解析 *)
                flush_pending ();
                let count =
                  match param with Some v when v > 0 -> v | _ -> 0
                in
                let count = min count (max 0 (n - !i)) in
                if count > 0 then begin
                  (match (!st).dest with
                   | Pict ->
                       Buffer.add_substring pict_buf data !i count;
                       pict_nibble := -1
                   | _ -> ());
                  i := !i + count
                end
              end else begin
                flush_pending ();
                handle_control name param
              end
            end else if c2 = '\'' then begin
              (* \'hh 十六进制字节：不 flush 缓冲区，连续转义可以组成多字节字符 *)
              let k = !i + 2 in
              let hi = if k < n then hex_value data.[k] else -1 in
              let lo = if k + 1 < n then hex_value data.[k + 1] else -1 in
              if hi >= 0 && lo >= 0 then begin
                i := k + 2;
                let s = !st in
                if s.dest = Normal || s.dest = Info then begin
                  let target = target_of_state s in
                  if !uc_skip > 0 then decr uc_skip
                  else if target >= 0 then
                    add_byte target (current_codepage s) ((hi lsl 4) lor lo)
                end
              end else i := min n (!i + 2)
            end else begin
              flush_pending ();
              i := !i + 2;
              let s = !st in
              let target = target_of_state s in
              if s.dest = Normal || s.dest = Info then begin
                match c2 with
                | '*' ->
                    if s.dest = Normal then
                      st := { s with after_star = true }
                | '~' ->
                    if !uc_skip > 0 then decr uc_skip
                    else append_target target " "
                | '_' ->
                    if !uc_skip > 0 then decr uc_skip
                    else append_target target "-"
                | '\\' | '{' | '}' ->
                    if !uc_skip > 0 then decr uc_skip
                    else if target >= 0 then append_char_target target c2
                | '-' -> ()
                | _ -> ()
              end
            end
          end
        end else if c = '\r' || c = '\n' then
          incr i
        else begin
          let s = !st in
          (match s.dest with
           | Pict ->
               let v = hex_value c in
               if v >= 0 then begin
                 if !pict_nibble < 0 then pict_nibble := v
                 else begin
                   Buffer.add_char pict_buf
                     (Char.chr ((!pict_nibble lsl 4) lor v));
                   pict_nibble := -1
                 end
               end;
               incr i
           | Skip | Fonttbl -> incr i
           | Info | Normal ->
               if !uc_skip > 0 then begin
                 decr uc_skip;
                 incr i
               end else begin
                 let target = target_of_state s in
                 if target < 0 then incr i
                 else if Char.code c < 0x80 then begin
                   flush_pending ();
                   append_char_target target c;
                   incr i
                 end else begin
                   add_byte target (current_codepage s) (Char.code c);
                   incr i
                 end
               end)
        end
      done;
      flush_pending ();
      (match !st.dest with
       | Pict ->
           let outer =
             match !stack with prev :: _ -> prev | [] -> initial_state
           in
           finalize_pict outer
       | _ -> ());
      if !table_active then end_row !st
      else if (!st).dest = Normal then flush_par !st;
      (* 元数据 *)
      let raw_title = collapse_spaces (Buffer.contents info_title_buf) in
      let raw_author = collapse_spaces (Buffer.contents info_author_buf) in
      let base = Filename.basename path in
      let file_title =
        try Filename.chop_extension base with Invalid_argument _ -> base
      in
      let doc_title =
        if has_meaningful_meta raw_title then raw_title
        else if file_title <> "" then file_title
        else "Unknown"
      in
      let doc_author =
        if has_meaningful_meta raw_author then raw_author else "Unknown"
      in
      (* 生成章节：以标题段落（\sN / \outlinelevel）切分；没有标题时单章 *)
      let ordered_blocks = List.rev !blocks in
      let has_heading =
        List.exists (fun (h, _) -> h > 0) ordered_blocks
      in
      let chapters =
        if ordered_blocks = [] then []
        else if not has_heading then
          [{
            c_title = doc_title;
            c_paragraphs =
              List.map (fun (_, t) ->
                { p_text = t; p_tag = "p" }
              ) ordered_blocks;
            c_depth = 0;
            c_is_cover = false;
          }]
        else begin
          let chapters = ref [] in
          let cur_title = ref doc_title in
          let cur_depth = ref 0 in
          let cur_paras = ref [] in
          let flush_chapter () =
            if !cur_paras <> [] then begin
              let title =
                let t = sanitize_plain_title !cur_title in
                if t = "" then doc_title else truncate_utf8_chars t 80
              in
              chapters := {
                c_title = title;
                c_paragraphs = List.rev !cur_paras;
                c_depth = max 0 !cur_depth;
                c_is_cover = false;
              } :: !chapters;
              cur_paras := []
            end
          in
          List.iter (fun (hlevel, text) ->
            let p_tag = if hlevel > 0 then "h" else "p" in
            let para = { p_text = text; p_tag } in
            if hlevel > 0 then begin
              flush_chapter ();
              cur_title := sanitize_plain_title text;
              cur_depth := max 0 (hlevel - 1);
              cur_paras := [para]
            end else
              cur_paras := para :: !cur_paras
          ) ordered_blocks;
          flush_chapter ();
          List.rev !chapters
        end
      in
      if chapters = [] then Error "RTF document contains no readable text"
      else begin
        let total_chars =
          List.fold_left (fun acc ch ->
            List.fold_left (fun a p -> a + String.length p.p_text) acc
              ch.c_paragraphs
          ) 0 chapters
        in
        Ok {
          title = doc_title;
          author = doc_author;
          chapters;
          total_chars;
          cover_image = None;
        }
      end
    end
  with exn -> Error (Printexc.to_string exn)
