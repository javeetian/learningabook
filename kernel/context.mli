open Plugin_intf

val create : Event_bus.t -> context
val update_book      : context -> book_handle -> unit
val update_page      : context -> page_number -> unit
val update_selection : context -> string -> int -> int -> unit
val clear_selection  : context -> unit
val set_theme        : context -> [ `Light | `Dark | `Paper | `Ocean | `Forest | `Custom ] -> unit
val toggle_theme     : context -> unit
val set_target_page  : context -> page_number -> unit
val take_target_page : context -> page_number option
