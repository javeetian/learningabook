type handler = string -> string -> unit
type t

val create      : unit -> t
val publish     : t -> string -> string -> unit
val subscribe   : t -> string -> handler -> unit
val unsubscribe : t -> string -> handler -> unit
