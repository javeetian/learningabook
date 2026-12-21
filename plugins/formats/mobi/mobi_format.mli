val name : string
val version : string
val description : string
val extensions : string list
val parse : string -> (Book_format.document, string) result
