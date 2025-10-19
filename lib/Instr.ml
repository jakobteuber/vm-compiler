type instr = 
| Label of string
| Debug
| Loadc of int
| Loadcl of string
| Add
| Sub
| Mul
| Div
| Mod
| And
| Or
| Xor
| Eq
| Neq
| Le
| Leq
| Gr
| Geq
| Not
| Neg
| Load
| Store
| Loada of int 
| Storea of int
| Pop
| Jump of string
| Jumpz of string 
| Jumpi of string
| Dup
| CAlloc of int 
| New
| CMark
| Call
| Slide of int 
| Enter of int 
| CReturn
| Loadrc of int 
| Loadr of int 
| Storer of int
| Halt
| Print
| Getbasic
| Mkbasic
| Pushloc of int 
| Pushglob of int 
| PufAlloc of int  
| Apply
| Apply0
| Cons
| Copyglob
| Eval
| Getvec of int 
| PufMark of string 
| Mark0
| Mkclos of string 
| Mkfunkval of string 
| Mkvec of int
| Mkvec0
| Nil
| PufReturn of int 
| Rewrite of int 
| Targ of int 
| Popenv
| Update
| Wrap
| Get of int 
| Tlist of string
| Construct0 of (string * string)
| Construct1 of (string * string)
| Destruct of string
| Move of (int * int)
| Try of string
| Restore of string
| Raise
;;