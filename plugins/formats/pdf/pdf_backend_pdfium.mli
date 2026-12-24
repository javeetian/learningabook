type doc = int

val name : string
val available : unit -> bool
val open_document : ?password:string -> string -> (int, string) result
val probe_document : ?password:string -> string -> (unit, string) result
val page_count : int -> int
val page_info : int -> int -> (Book_format.fixed_page_info, string) result
val page_text : int -> int -> (string, string) result
val outline : int -> Book_format.fixed_outline_entry list
val metadata : int -> string * string
val page_layout : int -> int -> (Book_format.fixed_text_layout, string) result
val page_links : int -> int -> (Book_format.fixed_link list, string) result
val render_page :
  int -> page:int -> max_width:int -> max_height:int ->
  (Book_format.fixed_page_image, string) result
val render_page_theme :
  int -> page:int -> max_width:int -> max_height:int ->
  theme_bg:int * int * int -> theme_fg:int * int * int ->
  (Book_format.fixed_page_image, string) result
val close : int -> unit
