open Core
open Angstrom
open Angstrom.Let_syntax
open Lexer
open PufAst
open Util

(* Parsing
     e ::=
     | 0
     | x 
     | ( ★ e ) | ( e1 ★ e2 )
     | (if e0 then e1 else e2 )
     | (e′ e0 ... ek)
     | (fun x0 ... xk -> e)
     | (let x1 = e1 in e0 )
     | (let rec x1 = e1 and ... and xk = ek in e0)
*)

let id = identifier [
  "if"; "then"; "else"; "fun"; "let"; "rec"; "and"; "not"; "in";
]
 
let full_expr = fix (fun expr ->
  let const_expr = (
    let* k = number in 
    return (Const k) 
  ) <?> "Const literal" in
  
  let var_expr = (
    let* i = id in 
    return (Var i) 
  ) <?> "Variable use" in

  let paren_expr = 
    let* _ = lex_str "(" in 
    let* r = expr  in
    let* _ = lex_str ")"  in
    return r
  in 

  let basic_expression = choice [const_expr; var_expr; paren_expr] in 

  let func_apply = 
    let* first = basic_expression in
    let* args = many basic_expression in 
    match args with
    | [] -> return first
    | _ -> return (FunApply(first::args))
  in 

  let if_expr = (
    let* _ = lex_str "if" in
    let* cond =  expr in
    let* _ = lex_str "then" in
    let* then_br = expr in
    let* _ = lex_str "else" in
    let* else_br = expr  in
    return (If(cond, then_br, else_br))
  ) <?> "If expression" in 
  
  let func_literal = (
    let* _ = lex_str "fun" in
    let* args = many1 id in 
    let* _ = lex_str "->" in
    let* body = expr in 
    return (FunDef(args, body))
  ) <?> "Function literal" in
  
  let binding = (
    let* _ = lex_str "let" in 
    let* id = id in
    let* _ = lex_str "="  in
    let* rval = expr in
    let* _ = lex_str "in"  in
    let* remaining = expr in
    return (Let(id, rval, remaining))
  ) <?> "Let binding" in
  
  let rec_binding = (
    let and_cont = 
      let* _ = lex_str "and" in 
      let* id = id in 
      let* _ = lex_str "=" in 
      let* rval = expr in 
      return (id, rval)
    in
    let* _ = lex_str "let" in
    let* _ = lex_str "rec" in
    let* first_id = id in 
    let* _ = lex_str "=" in 
    let* first_expr = expr in 
    let* tail = many and_cont in
    let* _ = lex_str "in" in
    let* remaining = expr in
    return (LetRec((first_id, first_expr) :: tail, remaining))
  ) <?> "Recursive let binding" in
      
  let atom_expr = (
    choice [if_expr; func_literal; binding; rec_binding; func_apply;] 
  ) <?> "Atomic expression" in 
  
  let unary_expr = (
    let* op = lex_choice ["not"; "-"] in
    let* e = atom_expr in
    return (Unary(op, e))
  ) <?> "Unary expression" in

  let simple_expr = (
    choice [unary_expr; atom_expr]  
  ) <?> "Simple expression" in

  let binary_template operators children = 
    let* first = children in 
    let rec loop left = option left (
      let* op = lex_choice operators in 
      let* right = children in 
      loop (Binary(op, left, right))
    ) in loop first
  in

  let mul_expr = binary_template ["*"; "/"; "%"] simple_expr <?> "Mul" in 
  let add_expr = binary_template ["+"; "-"] mul_expr <?> "Add" in
  let cmp_expr = binary_template ["<="; "<"; ">="; ">"] add_expr <?> "Cmp" in
  let and_expr = binary_template ["&&"] cmp_expr <?> "And" in 
  let or_expr = binary_template ["||"] and_expr <?> "Or" in
  let eq_expr = binary_template ["=="; "!="] or_expr <?> "Eq" in  

  eq_expr <?> "expression"
)
    

let parse text =
  let r = parse_string 
    ~consume:Consume.Prefix
    (whitespace *> full_expr) 
    text 
  in 
  match r with 
  | Result.Ok ast -> ast 
  | Result.Error e -> failwith e
  ;;


(* Context *)
type address = 
| Local of int 
| Global of int

type context = {
  active: CodeGen.t;
  final: CodeGen.t;
  names: address String.Map.t;
  stack_distance: int;
  use_call_by_need: bool;
}

let write ctx = CodeGen.push ctx.active

let bind_local ctx name =
  let next = ctx.stack_distance + 1 in 
  { ctx with 
  names = Map.set ctx.names ~key:name ~data:(Local next);
  stack_distance = next
  }

let find ctx name =
  match Map.find ctx.names name with 
  | Some(addr) -> addr
  | None -> failwithf "cannot find `%s`" name ()
  

let add_sd ctx delta = {
  ctx with stack_distance = ctx.stack_distance + delta
}

let for_function ctx (args: string list) (globals: string list) =
  let l = args 
    |> List.mapi ~f:(fun i n -> n, Local(-i)) 
    |> String.Map.of_alist_exn in 
  let g = globals
    |> List.mapi ~f:(fun i n -> n, Global(i)) 
    |> String.Map.of_alist_exn in 
  let env = Map.merge l g ~f:(fun ~key:_ -> function
  | `Left v -> Some v 
  | `Right v -> Some v 
  | `Both(v, _) -> Some v
  ) in
  let ctx = { ctx with 
     active = CodeGen.empty ();
     stack_distance = 0;
     names = env;
   } in
   ctx 

(* Find free variables *)
let free_vars e = 
  let rec collect bound = function
  | Const(_) -> []
  | Var(name) -> 
    let is_bound = List.mem bound name ~equal:String.equal in 
    if is_bound then [] else [name]
  | Unary(_, e) -> collect bound e 
  | Binary(_, a, b) -> (collect bound a) @ (collect bound b)
  | If(c, t, e) -> (collect bound c) @ (collect bound t) @ (collect bound e) 
  | FunApply(es) -> 
    es 
    |> List.map ~f:(fun e -> collect bound e) 
    |> List.concat
  | FunDef(args, e) -> collect (args @ bound) e
  | Let(name, a, b) -> (collect bound a) @ (collect (name::bound) b)
  | LetRec(binds, cont) -> 
    let new_bound = List.map binds ~f:(fun (n, _) -> n) in
    let bound = new_bound @ bound in
    let sub = List.map binds ~f:(fun (_, e) -> collect bound e) in 
    (List.concat sub) @ (collect bound cont)
  in
  collect [] e
  |> List.dedup_and_sort ~compare:String.compare
;;


(* Code Generation *)

let rec getvar ctx name =
  let v = find ctx name in 
  match v with
  | Local(addr) -> 
    write ctx (Pushloc (ctx.stack_distance - addr))
  | Global(addr) -> 
    write ctx (Pushloc addr)

and eval ctx = 
  if ctx.use_call_by_need then 
    write ctx Eval
  else 
    ()

(* Generate code to produce a pointer to a value on the stack *)
and code_value ctx = function
| Const(i) -> 
  code_basic ctx (Const i);
  write ctx Mkbasic;

| Unary(op, e) -> 
  code_basic ctx (Unary(op, e));
  write ctx Mkbasic;

| Binary(op, a, b) -> 
  code_basic ctx (Binary(op, a, b));
  write ctx Mkbasic;

| If(c, t, e) -> 
  let a = new_label() in 
  let b = new_label() in 
  code_basic ctx c;
  write ctx (Jumpz a);
  code_value ctx t;
  write ctx (Jump b);
  write ctx (Label a);
  code_value ctx e;
  write ctx (Label b);

| Var(name) -> 
  getvar ctx name;
  eval ctx;

| Let(name, e, cont) -> 
  code_maybe_closure ctx e;
  let ctx = bind_local ctx name in 
  code_value ctx cont;
  write ctx (Slide 1);

| LetRec(binds, cont) -> 
  let n = List.length binds in 
  let ctx = 
    binds 
    |> List.fold ~init:ctx ~f:(fun acc (id,_) -> 
    bind_local acc id
    ) in
  write ctx (PufAlloc n);
  binds |> List.iteri ~f:(fun i (_, e) -> 
    code_maybe_closure ctx e;
    write ctx (Rewrite (n - i));
  );
  code_value ctx cont;
  write ctx (Slide n);

| FunDef(args, e) as func -> 
  let a = new_label() in 
  let free = free_vars func in
  free |> List.iteri ~f:(fun i name -> 
    let ctx = add_sd ctx i in 
    getvar ctx name;
  );
  write ctx (Mkvec (List.length free)); 
  write ctx (Mkfunkval a);

  let arglen = List.length args in 
  let f_ctx = for_function ctx args free in 
  write f_ctx (Label a);
  write f_ctx (Targ arglen);
  code_value f_ctx e;
  write f_ctx (PufReturn arglen);
  CodeGen.append ctx.final f_ctx.active;

| FunApply(f::args) -> 
  let a = new_label() in 
  write ctx (PufMark a); 
  args |> List.rev 
  |> List.iteri ~f:(fun i e -> 
    let ctx = add_sd ctx (i + 3) in 
    code_maybe_closure ctx e;
  );
  let ctx = add_sd ctx (3 + List.length args) in
  code_value ctx f;
  write ctx Apply;
  write ctx (Label a);

| _ -> failwith "todo"

(* Generate code to produce a basic integer on the stack *)
and code_basic ctx = function 
| Const(i) -> 
  write ctx (Loadc i);

| Unary(op, e) -> 
  code_basic ctx e; 
  write ctx (match op with 
  | "not" -> Not
  | "-" -> Neg
  | _ -> failwithf "bad unary operator `%s`" op ()
  );

| Binary(op, a, b) -> 
  code_basic ctx a;
  code_basic (add_sd ctx 1) b;
  write ctx (match op with 
  | "+" -> Add
  | "-" -> Sub
  | "*" -> Mul
  | "/" -> Div
  | "%" -> Mod
  | "&&" -> And
  | "||" -> Or
  | "<=" -> Leq
  | "<" -> Le
  | ">=" -> Geq
  | ">" -> Gr
  | "==" -> Eq
  | "!=" -> Neq
  | _ -> failwithf "bad binary operator `%s`" op ()
  )

| If(c, t, e) -> 
  let a = new_label() in 
  let b = new_label() in
  code_basic ctx c;
  write ctx (Jumpz a);
  code_basic ctx t;
  write ctx (Jump b);
  write ctx (Label a);
  code_basic ctx e;
  write ctx (Label b);

| e -> 
  code_value ctx e;
  write ctx Getbasic;

(* Produce code to create *)
and code_maybe_closure ctx e = 
  if ctx.use_call_by_need then
    code_closure ctx e 
  else 
    code_value ctx e

(* Generate code to produce a pointer to a closure on the stack
   that materializes a pointer to the value on the stack when 
   called *)
and code_closure ctx = function
| e ->  
  let free = free_vars e in
  List.iteri free ~f:(fun i name -> 
    let ctx = add_sd ctx i in 
    getvar ctx name;
  );
  write ctx (Mkvec (List.length free));
  let a = new_label() in 
  let b = new_label() in 
  write ctx (Mkclos a);
  write ctx (Jump b);
  write ctx (Label a);
  code_value (for_function ctx [] free) e;
  write ctx Update;
  write ctx (Label b);
;;

(* Generate code for an entire program *)
let code call_by_need expression =
  let ctx = {
    active = CodeGen.empty ();
    final = CodeGen.empty ();
    names = String.Map.empty;
    stack_distance = 0;
    use_call_by_need = call_by_need;
  } in 
  code_value ctx expression;
  write ctx Halt;
  CodeGen.append ctx.active ctx.final;
  print_endline (CodeGen.to_string ctx.active)
;;

(* Compile a full program *)
let compile call_by_need text =
  let ast = parse text in 
  Printf.eprintf "/* Ast: \n";
  Sexp.output_hum Out_channel.stderr (ast |> sexp_of_expr);
  Printf.eprintf "\n*/\n\n%!";
  code call_by_need ast;
;;
