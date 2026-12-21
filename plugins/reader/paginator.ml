open Book_format

type page = {
  page_num : int;
  paragraphs : paragraph list;
  chapter_title : string;
}

(** 估算段落行数 *)
let estimate_para_lines (p : paragraph) (chars_per_line : int) : int =
  let len = String.length p.p_text in
  if len = 0 then 1
  else (len + chars_per_line - 1) / chars_per_line

(** 将段落按窗口尺寸切分为页。

    @param chars_per_line 每行字符数 ≈ 窗口宽度 / 字体宽度
    @param lines_per_page 每页行数  ≈ (窗口高度 - UI高度) / 行高 *)
let paginate
    ~(paragraphs : paragraph list)
    ~(chapter_title : string)
    ~(chars_per_line : int)
    ~(lines_per_page : int)
    : page list =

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

  push_page ();
  List.rev !pages
