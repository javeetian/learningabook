val name : string
val version : string
val description : string
val extensions : string list
val open_document :
  ?password:string -> string -> (Book_format.fixed_document, string) result
val probe_open : ?password:string -> string -> (unit, string) result
