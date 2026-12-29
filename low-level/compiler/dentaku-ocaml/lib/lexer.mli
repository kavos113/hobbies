type lexer

exception Invalid_char

val lexer_of_string : string -> lexer
val tokenize : lexer -> Token.t list
