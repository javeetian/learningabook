type page = {
  page_num : int;
  paragraphs : Epub_parser.paragraph list;
  chapter_title : string;
}

val paginate :
  paragraphs:Epub_parser.paragraph list ->
  chapter_title:string ->
  chars_per_line:int ->
  lines_per_page:int ->
  page list
