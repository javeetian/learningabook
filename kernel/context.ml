open Plugin_intf

(** 创建一个初始化好的 context 对象 *)
let create (eb : Event_bus.t) : context =
  {
    current_book    = None;
    current_page    = 1;
    selected_text   = None;
    selection_range = None;
    theme           = `Light;
    font_size       = 16;
    sidebar_visible = true;
    target_page     = None;
    event_bus       = eb;
  }

(** 快捷更新方法 —— 由内核调用，确保原子性 *)
let update_book (ctx : context) (book : book_handle) =
  ctx.current_book <- Some book;
  ctx.current_page <- 1

let update_page (ctx : context) (page : page_number) =
  ctx.current_page <- page

let update_selection (ctx : context) (text : string) (start_off : int) (end_off : int) =
  ctx.selected_text <- Some text;
  ctx.selection_range <- Some (start_off, end_off)

let clear_selection (ctx : context) =
  ctx.selected_text <- None;
  ctx.selection_range <- None

let set_theme (ctx : context) (theme : [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ]) =
  ctx.theme <- theme

let toggle_theme (ctx : context) =
  ctx.theme <- (match ctx.theme with
    | `Light -> `Dark
    | `Dark -> `Paper
    | `Paper -> `Ocean
    | `Ocean -> `Forest
    | `Forest -> `Custom
    | `Custom -> `Light)

let set_target_page (ctx : context) (page : page_number) =
  ctx.target_page <- Some page

let take_target_page (ctx : context) : page_number option =
  let p = ctx.target_page in
  ctx.target_page <- None;
  p
