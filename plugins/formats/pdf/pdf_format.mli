val name : string
val version : string
val description : string
val extensions : string list
val open_document : string -> (Book_format.fixed_document, string) result
