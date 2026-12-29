type lexer

val lexer_of_string : string -> lexer
val tokenize : lexer -> Token.t list
