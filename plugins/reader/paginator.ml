open Epub_parser

type page = {
  page_num : int;
  paragraphs : paragraph list;
  chapter_title : string;
}

(** 估算段落行数。阶段一用简单字符计数估算，阶段二用实际像素测量 *)
let estimate_para_lines (p : paragraph) (chars_per_line : int) : int =
  let len = String.length p.p_text in
  if len = 0 then 1
  else (len + chars_per_line - 1) / chars_per_line

(** 根据窗口高度、字体大小，将全部段落切分为页

    算法：
    遍历每个段落，估算其所需的行数。
    如果当前页累积行数 + 新段落行数 > 每页行数上限，
    则当前页已满，开始新页。 *)
let paginate
    ~(paragraphs : paragraph list)
    ~(chapter_title : string)
    ~(line_height : int)
    ~(lines_per_page : int)
    : page list =

  (* 估算每行字符数：假设等宽字体，chars_per_line ≈ window_width / (font_size * 0.6) *)
  let chars_per_line = max 1 (80 * 16 / line_height) in

  let pages = ref [] in
  let current_page_paras = ref [] in
  let current_page_lines = ref 0 in
  let page_counter = ref 1 in

  let push_page () =
    if !current_page_paras <> [] then
      let p = {
        page_num = !page_counter;
        paragraphs = List.rev !current_page_paras;
        chapter_title;
      } in
      pages := p :: !pages;
      incr page_counter;
      current_page_paras := [];
      current_page_lines := 0
  in

  List.iter (fun p ->
    let para_lines = estimate_para_lines p chars_per_line in
    if !current_page_lines + para_lines > lines_per_page && !current_page_paras <> [] then begin
      push_page ();
      current_page_lines := para_lines;
      current_page_paras := [p]
    end else begin
      current_page_lines := !current_page_lines + para_lines;
      current_page_paras := p :: !current_page_paras
    end
  ) paragraphs;

  (* 最后一页 *)
  push_page ();

  List.rev !pages
