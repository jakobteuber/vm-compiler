type t = Instr.instr list ref

val empty: unit -> t
val push: t -> Instr.instr -> unit 
val append: t -> t -> unit
val to_string: t -> string