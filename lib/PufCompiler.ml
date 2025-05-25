open Core 

 type expr = 
  | Const of int 
  | Var of string
  | Unary of (string * expr) 
  | Binary of (string * expr * expr)
  | If of (expr * expr * expr)
  | FunAppy of (expr list) 
  | FunDef of (string list * expr)
  | Let of (string * expr * expr)
  | LetRec of ((string * expr) list)

  (*
     e ::=
     b | x | ( ✷ e ) | ( e1 ✷ e2 )
     | (if e0 then e1 else e2 )
     | ( e ′ e 0 . . . e k −1 )
     | (fun x0 . . . xk−1 → e)
     | (let x1 = e1 in e0 )
     | (let rec x1 = e1 and . . . and xn = en in e0 )
   *)

 
let parse text =
  let open Angstrom in 
  let open Angstrom.Let_syntax in

  let whitespace = take_while Char.is_whitespace in 
 
  let lex p = whitespace *> p <* whitespace in
 
  let lex_str s = lex (string s) in
 
  let identifier = lex (take_while1 Char.is_alphanum) in 
 
  let number = lex (take_while1 Char.is_digit) >>| Int.of_string in 
 
  let paren p = lex_str "(" *> p <* lex_str ")" in
 
  let lex_coice list = list |> List.map ~f:lex_str |> choice in 
 
  let unary_op = lex_coice ["not"; "-"] in
 
  let binary_op = 
    lex_coice ["+"; "-"; "*"; "/"; "%"; "&&"; "||"; "=="; "!="; "<="; "<"; ">="; ">"] in 
 
  let full_expr =
    fix (fun expr ->
      let const_expr = let+ k = number in Const k in
  
      let var_expr = let+ i = identifier in Var i in 
  
      let unary_expr = 
        let+ op = unary_op  
        and+ e = expr 
        in Unary(op, e)
      in
  
      let binary_expr = 
        let+ e1 = expr
        and+ op = binary_op
        and+ e2 = expr 
        in Binary(op, e1, e2)
      in
  
      let if_expr = 
        let+ cond = lex_str "if" *> expr 
        and+ then_br = lex_str "then" *> expr 
        and+ else_br = lex_str "else" *> expr 
        in If(cond, then_br, else_br)
      in 
  
      let func_apply = 
        let+ exprs = many expr
        in FunAppy(exprs)
      in
  
      let func_litteral = 
        let+ args = lex_str "fun" *> many identifier
        and+ body = lex_str "->" *> expr 
        in FunDef(args, body)
      in
  
      let binding = 
        let+ id = lex_str "let" *> identifier 
        and+ rval = lex_str "=" *> expr 
        and+ rest = lex_str "and" *> expr
        in Let(id, rval, rest)
      in
  
      let rec_binding = 
        let and_cont = 
          let+ id = lex_str "and" *> identifier
          and+ rval = lex_str "=" *> expr
          in (id, rval)
        in
        let+ first_id = lex_str "let" *> lex_str "rec" *> identifier
        and+ first_expr = lex_str "=" *> expr
        and+ tail = many and_cont 
        in LetRec((first_id, first_expr) :: tail)
      in
  
      choice [
        const_expr;
        var_expr;
        unary_expr;
        paren binary_expr;
        if_expr;
        func_apply;
        func_litteral;
        binding;
        rec_binding;
        paren expr;
     ]
    )
    in

  let r = Angstrom.parse_string ~consume:All full_expr text in 
  match r with 
  | Result.Ok ast -> ast 
  | Result.Error _ -> failwith "could not parse"

let compile text = text
