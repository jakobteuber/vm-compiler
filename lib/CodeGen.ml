open Core
open Instr
open Printf

let write_instr out = function
| Label n -> bprintf out "%s:\n" n; 
| Debug -> bprintf out "debug\n";
| Loadc i -> bprintf out "loadc %d\n" i;
| Loadcl l -> bprintf out "loadc %s\n" l;
| Add -> bprintf out "add\n";
| Sub -> bprintf out "sub\n";
| Mul -> bprintf out "mul\n";
| Div -> bprintf out "div\n";
| Mod -> bprintf out "mod\n";
| And -> bprintf out "and\n";
| Or -> bprintf out "or\n";
| Xor -> bprintf out "xor\n";
| Eq -> bprintf out "eq\n";
| Neq -> bprintf out "neq\n";
| Le -> bprintf out "le\n";
| Leq -> bprintf out "leq\n";
| Gr -> bprintf out "gr\n";
| Geq -> bprintf out "geq\n";
| Not -> bprintf out "not\n";
| Neg -> bprintf out "neg\n";
| Load -> bprintf out "load\n";
| Store -> bprintf out "store\n";
| Loada i -> bprintf out "loada %d\n" i;
| Storea i -> bprintf out "storea %d\n" i;
| Pop -> bprintf out "pop\n";
| Jump l -> bprintf out "jump %s\n" l;
| Jumpz l -> bprintf out "jumpz %s\n" l;
| Jumpi l -> bprintf out "jumpi %s\n" l;
| Dup -> bprintf out "dup\n";
| CAlloc i -> bprintf out "alloc %d\n" i;
| New -> bprintf out "new\n";
| CMark -> bprintf out "mark\n";
| Call -> bprintf out "call\n";
| Slide i -> bprintf out "slide %d\n" i;
| Enter i -> bprintf out "enter %d\n" i;
| CReturn -> bprintf out "return\n";
| Loadrc i -> bprintf out "loadrc %d\n" i;
| Loadr i -> bprintf out "loadr %d\n" i;
| Storer i -> bprintf out "storer %d\n" i;
| Halt -> bprintf out "halt\n";
| Print -> bprintf out "print\n";
| Getbasic -> bprintf out "getbasic\n";
| Mkbasic -> bprintf out "mkbasic\n";
| Pushloc i -> bprintf out "pushloc %d\n" i;
| Pushglob i -> bprintf out "pushglob %d\n" i;
| PufAlloc i -> bprintf out "alloc %d\n" i;
| Apply -> bprintf out "apply\n";
| Apply0 -> bprintf out "apply0\n";
| Cons -> bprintf out "cons\n";
| Copyglob -> bprintf out "copyglob\n"; 
| Eval -> bprintf out "eval\n";
| Getvec i -> bprintf out "getvec %d\n" i;
| PufMark l -> bprintf out "mark %s\n" l;
| Mark0 -> bprintf out "mark0\n";
| Mkclos l -> bprintf out "mkclos %s\n" l;
| Mkfunkval l -> bprintf out "mkfunval %s\n" l;
| Mkvec i  -> bprintf out "mkvec %d\n" i;
| Mkvec0 -> bprintf out "mkvec0\n";
| Nil -> bprintf out "nil\n";
| PufReturn i -> bprintf out "return %d\n" i;
| Rewrite i -> bprintf out "rewrite %d\n" i;
| Targ i -> bprintf out "targ %d\n" i;
| Popenv -> bprintf out "popenv\n";
| Update -> bprintf out "update\n";
| Wrap -> bprintf out "wrap\n";
| Get i -> bprintf out "get %d\n" i;
| Tlist l -> bprintf out "tlist %s\n" l;
| Construct0(t, j) -> bprintf out "construct0 %s %s\n" t j;
| Construct1(t, j) -> bprintf out "construct %s %s\n" t j;
| Destruct t -> bprintf out "destruct %s\n" t;
| Move(i, j) -> bprintf out "move %d %d\n" i j;
| Try l -> bprintf out "try %s\n" l;
| Restore l -> bprintf out "restore %s\n" l;
| Raise -> bprintf out "raise\n";
;;

let write instrs = 
  instrs
  |> List.rev 
  |> List.fold 
    ~init:(Buffer.create 0)
    ~f:(fun out i -> write_instr out i; out)
  |> Buffer.contents
;;

let peephole = function
| Slide(i)::Slide(j)::t -> Slide(i + j)::t
| PufAlloc(i)::PufAlloc(j)::t -> PufAlloc(i + j)::t
| CAlloc(i)::CAlloc(j)::t -> CAlloc(i + j)::t
| Enter(i)::Enter(j)::t -> Enter(i + j)::t
| Slide(0)::t -> t
| Enter(0)::t -> t 
| CAlloc(0)::t -> t 
| PufAlloc(0)::t -> t
| Pushloc(0)::t -> Dup::t
| CReturn::CReturn::t -> CReturn::t 
| Halt::Halt::t -> Halt::t
| Eval::Eval::t -> Eval::t
| Loadc(i)::Load::t -> Loada(i)::t
| Loadc(i)::Store::t -> Storea(i)::t
| Loadrc(i)::Load::t -> Loadr(i)::t
| Loadrc(i)::Store::t -> Storer(i)::t
| Loada(i)::Loada(j)::t when i = j -> Dup::Loada(i)::t
| Loadr(i)::Loadr(j)::t when i = j -> Dup::Loadr(i)::t
| Loadc(i)::Loadc(j)::t when i = j -> Dup::Loadc(i)::t
| Loadrc(i)::Loadrc(j)::t when i = j -> Dup::Loadrc(i)::t
| Pushloc(i)::Pushloc(j)::t when i = j -> Dup::Pushloc(i)::t
| Pushglob(i)::Pushglob(j)::t when i = j -> Dup::Pushglob(i)::t
| list -> list
;;

type t = Instr.instr list ref;;

let empty () = ref [];;

let push out_ref i = 
  let out = !out_ref in 
  let out = i::out in 
  let out = peephole out in 
  out_ref := out
;;

let append o n = 
  !n 
  |> List.rev 
  |> List.iter ~f:(fun i -> push o i)

let to_string out_ref =
  !out_ref
  |> write
;;