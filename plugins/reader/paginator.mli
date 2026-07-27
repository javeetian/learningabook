type page = {
  page_num : int;
  paragraphs : Epub_parser.paragraph list;
  chapter_title : string;
}

(** 根据窗口高度、字体大小，将全部段落切分为页 *)
val paginate :
  paragraphs:Epub_parser.paragraph list ->
  chapter_title:string ->
  line_height:int ->
  lines_per_page:int ->
  page list
