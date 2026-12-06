type node

val text : string -> node
val raw : string -> node
val escape_text : string -> string
val to_string : node -> string
