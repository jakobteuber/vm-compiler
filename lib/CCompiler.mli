open CAst

val parse_expr: string -> expr 
val parse_stmt: string -> stmt 
val parse_program: string -> decl list
val compile: string -> unit