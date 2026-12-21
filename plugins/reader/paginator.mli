type page = {
  page_num : int;
  paragraphs : Book_format.paragraph list;
  chapter_title : string;
}

val paginate :
  paragraphs:Book_format.paragraph list ->
  chapter_title:string ->
  chars_per_line:int ->
  lines_per_page:int ->
  page list
