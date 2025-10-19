open Core
open Printf
open Angstrom
open Angstrom.Let_syntax
open Lexer
open CAst
open Util

let id = identifier ["alignas"; "alignof"; "auto"; "bool"; "break"; "case";
       "char"; "const"; "constexpr"; "continue"; "default";
       "do"; "double"; "else"; "enum"; "extern"; "false";
       "float"; "for"; "goto"; "if"; "inline"; "int"; "long";
       "nullptr"; "register"; "restrict"; "return"; "short";
       "signed"; "sizeof"; "static"; "static_assert"; "struct";
       "switch"; "thread_local"; "true"; "typedef"; "typeof";
       "typeof_unqual"; "union"; "unsigned"; "void"; "volatile";
       "while"; ] 

let full_expr = fix (fun expr ->
  let const_expr = (
    let* k = number in
    return (Const k)
  ) <?> "Const literal" in

  let var_expr = (
    let* i = id in
    return (Var i)
  ) <?> "Variable use" in

  let paren_expr = (
    let* _ = lex_str "(" in
    let* r = expr in
    let* _ = lex_str ")" in
    return r
  ) <?> "Parenthesis" in

  let atom_expr = (
    choice [ paren_expr; const_expr; var_expr ] 
  ) <?> "Atomic expression" in

  let fun_call = (
    let* f = atom_expr in
    let* _ = lex_str "(" in
    let* args = expr in
    let* _ = lex_str ")" in
    let rec flatten = function
      | Binary (",", a, b) -> (flatten a) @ (flatten b)
      | x -> [ x ]
    in
    return (FunCall (f, flatten args))
  ) <?> "Function call" in

  let postfix operators children =
    let* arg = children in
    let* op = lex_choice (operators @ [ "" ]) in
    if String.equal op "" then return arg
    else return (Unary ("x" ^ op, arg))
  in

  let prefix operators children =
    let* op = lex_choice (operators @ [ "" ]) in
    let* arg = children in
    if String.equal op "" then return arg
    else return (Unary (op ^ "x", arg))
  in

  let binary operators children =
    let* first = children in
    let rec loop left =
      option left
        (let* op = lex_choice operators in
         let* right = children in
         loop (Binary (op, left, right)))
    in
    loop first
  in

  let ternary children =
    let* first = children in
    let* _ = whitespace in
    let* next = peek_char in
    match next with
    | Some '?' ->
        let* _ = lex_str "?" in
        let* a = expr in
        let* _ = lex_str ":" in
        let* b = children in
        return (Ternary (first, a, b))
    | _ -> return first
  in

  let post = postfix [ "--"; "++" ] (choice [ fun_call; atom_expr ]) in
  let pre = prefix [ "--"; "++"; "+"; "-"; "!"; "~"; "*"; "&" ] post in
  let mul = binary [ "*"; "/"; "%" ] pre in
  let add = binary [ "+"; "-" ] mul in
  let shift = binary [ "<<"; ">>" ] add in
  let cmp = binary [ "<="; ">="; "<"; ">" ] shift in
  let eq = binary [ "=="; "!=" ] cmp in
  let bitand = binary [ "&" ] eq in
  let bitxor = binary [ "^" ] bitand in
  let bitor = binary [ "|" ] bitxor in
  let booland = binary [ "&&" ] bitor in
  let boolor = binary [ "||" ] booland in
  let ter = ternary boolor in
  let assign = binary [ "="; "+="; "-="; "*="; "/=";
    "%="; "<<="; ">>="; "&="; "^="; "|="; ] ter in
  let comma = binary [ "," ] assign in

  comma) <?> "expression"

let full_stmt = fix (fun stmt ->
  let block =
    let* _ = lex_str "{" in
    let* s = many stmt in
    let* _ = lex_str "}" in
    return (Block s)
  in

  let if_s =
    let* _ = lex_str "if" in
    let* _ = lex_str "(" in
    let* c = full_expr in
    let* _ = lex_str ")" in
    let* t = stmt in
    option
      (If (c, t, Empty))
      (let* _ = lex_str "else" in
       let* e = stmt in
       return (If (c, t, e)))
  in

  let while_s =
    let* _ = lex_str "while" in
    let* _ = lex_str "(" in
    let* c = full_expr in
    let* _ = lex_str ")" in
    let* b = stmt in
    return (While (c, b))
  in

  let do_while =
    let* _ = lex_str "do" in
    let* b = stmt in
    let* _ = lex_str "while" in
    let* _ = lex_str "(" in
    let* c = full_expr in
    let* _ = lex_str ")" in
    let* _ = lex_str ";" in
    return (DoWhile (c, b))
  in

  let for_s =
    let* _ = lex_str "for" in
    let* _ = lex_str "(" in
    let* init = full_expr in
    let* _ = lex_str ";" in
    let* cond = full_expr in
    let* _ = lex_str ";" in
    let* update = full_expr in
    let* _ = lex_str ")" in
    let* s = stmt in
    return (For (init, cond, update, s))
  in

  let expr_stmt =
    let* e = full_expr in
    let* _ = lex_str ";" in
    return (Expr e)
  in

  let ret =
    let* _ = lex_str "return" in
    let* e = full_expr in
    let* _ = lex_str ";" in
    return (Return e)
  in

  let empty =
    let* _ = lex_str ";" in
    return Empty
  in

  choice [ block; if_s; while_s; do_while; for_s; ret; empty; expr_stmt ]
) <?> "statement"

let full_program =
  let var_decl =
    let* _ = lex_str "int" in
    let* name = id in
    let* _ = lex_str ";" in
    return { ty = Int; name }
  in

  let arg_decl =
    let* _ = lex_str "int" in
    let* name = id in
    return { ty = Int; name }
  in

  let global_decl =
    let* v = var_decl in
    return (Variable v)
  in

  let func_decl =
    let* ret = lex_choice [ "void"; "int" ] in
    let* name = id in
    let* _ = lex_str "(" in
    let* args = sep_by (lex_str ",") arg_decl in
    let* _ = lex_str ")" in
    let* _ = lex_str "{" in
    let* vars = many var_decl in
    let* s = many full_stmt in
    let* _ = lex_str "}" in
    let ret = match ret with 
    | "void" -> Void 
    | "int" -> Int 
    | _ -> failwith "bad type"
    in
    let block = Block s in
    return (Function { name; ret; args; block; vars })
  in

  let* f = many (choice [ func_decl; global_decl ]) in
  return f

let parse parser text =
  let r = Angstrom.parse_string 
    ~consume:Consume.All 
    (whitespace *> parser) 
    text
  in
  match r with 
  | Result.Ok ast -> ast 
  | Result.Error e -> failwith e

let parse_expr = parse full_expr 
let parse_stmt = parse full_stmt 
let parse_program = parse full_program

type address = 
| Global of int 
| Local of int 
| FunLable of string

type context = { 
  out: CodeGen.t; 
  names: address String.Map.t 
}

let find ctx name = 
  match Map.find ctx.names name with
  | Some addr -> addr
  | None -> failwithf "Cannot resolve name: `%s`" name ()

let write ctx = CodeGen.push ctx.out

let max = List.fold ~init:0 ~f:Int.max

let rec code_left ctx = function
| Var name ->
  (match find ctx name with
  | Global addr -> write ctx (Loadc addr)
  | Local addr -> write ctx (Loadrc addr)
  | FunLable label -> write ctx (Loadcl label)
  );
  1

| _ -> failwith "todo"

and code_right ctx = function
| Binary ("=", Var name, b) ->
  let depth = code_right ctx b in
  (match find ctx name with
  | Global addr -> write ctx (Storea addr)
  | Local addr -> write ctx (Storer addr)
  | FunLable name -> failwithf "cannot override function %s" name ()
  );
  depth

| Binary ("=", a, b) ->
  let b_depth = code_right ctx b in
  let a_depth = code_left ctx a in
  write ctx Store;
  a_depth + b_depth

| Binary (op, a, b) ->
  let a_depth = code_right ctx a in
  let b_depth = code_right ctx b in
  (match op with
  | "," -> write ctx (Slide 1)
  | "|" -> write ctx Or
  | "&" -> write ctx And
  | "==" -> write ctx Eq
  | "!=" -> write ctx Neq
  | "<" -> write ctx Le
  | "<=" -> write ctx Leq
  | ">" -> write ctx Gr 
  | ">=" -> write ctx Geq
  | "<<" -> failwith "todo <<"
  | ">>" -> failwith "todo >>"
  | "+" -> write ctx Add
  | "-" -> write ctx Sub
  | "*" -> write ctx Mul
  | "/" -> write ctx Div
  | "%" -> write ctx Mod
  | _ -> failwithf "binop todo: %s" op ()
  );
  a_depth + b_depth

| Unary (op, e) ->
  let depth = code_right ctx e in
  (match op with
  | "++x" ->
      write ctx (Loadc 1);
      write ctx Add;
  | "--x" ->
      write ctx (Loadc 1);
      write ctx Sub;
  | "+x" -> ()
  | "-x" -> write ctx Neg;
  | "!x" -> write ctx Not;
  | _ -> failwithf "unop todo %s" op ()
  );
  depth + 1

| Ternary(i, t, e) -> 
  let a = new_label () in 
  let b = new_label () in 
  let d1 = code_right ctx i in 
  write ctx (Jumpz a);
  let d2 = code_right ctx t in 
  write ctx (Jump b);
  write ctx (Label a);
  let d3 = code_right ctx e in 
  write ctx (Label b);
  max [ d1; d2; d3; ]

| Const i ->
  write ctx (Loadc i);
  1

| Var name ->
  (match find ctx name with
  | Global addr -> write ctx (Loada addr)
  | Local addr -> write ctx (Loadr addr)
  | FunLable name -> write ctx (Loadcl name)
  );
  1

| FunCall (f, args) ->
  let arg_depth =
    args |> List.rev
    |> List.map ~f:(fun a -> code_right ctx a)
    |> List.fold ~init:0 ~f:( + )
  in
  write ctx CMark;
  let f_depth = code_right ctx f in
  write ctx Call;
  write ctx (Slide (List.length args - 1));
  arg_depth + 3 + f_depth

| e ->
  let depth = code_left ctx e in
  write ctx Load;
  depth

and code_stmt ctx = function
| Expr e ->
  let depth = code_right ctx e in
  write ctx Pop;
  depth

| Block stmts -> 
  stmts 
  |> List.map ~f:(fun s -> code_stmt ctx s) 
  |> max

| If (c, t, Empty) ->
  let a = new_label () in
  let c_depth = code_right ctx c in
  write ctx (Jumpz a);
  let t_depth = code_stmt ctx t in
  write ctx (Label a);
  max [ c_depth; t_depth ]

| If (c, t, e) ->
  let a = new_label () in
  let b = new_label () in
  let c_depth = code_right ctx c in
  write ctx (Jumpz a);
  let t_depth = code_stmt ctx t in
  write ctx (Jump b);
  write ctx (Label b);
  let e_depth = code_stmt ctx e in
  write ctx (Label b);
  max [ c_depth; t_depth; e_depth ]

| While (c, s) ->
  let a = new_label () in
  let b = new_label () in
  write ctx (Label a);
  let c_depth = code_right ctx c in
  write ctx (Jumpz b);
  let s_depth = code_stmt ctx s in
  write ctx (Jump a);
  write ctx (Label b);
  max [ c_depth; s_depth; ]

| DoWhile (c, s) ->
  let a = new_label () in
  let b = new_label () in 
  write ctx (Label a);
  let s_depth = code_stmt ctx s in
  let c_depth = code_right ctx c in
  write ctx (Jumpz b);
  write ctx (Jump a);
  write ctx (Label b);
  max [ s_depth; c_depth; ]

| For (init, cond, update, s) ->
  let a = new_label () in
  let b = new_label () in
  let d1 = code_right ctx init in
  write ctx Pop;
  write ctx (Label a);
  let d2 = code_right ctx cond in
  write ctx (Jumpz b);
  let d3 = code_stmt ctx s in
  let d4 = code_right ctx update in
  write ctx Pop;
  write ctx (Jump a);
  write ctx (Label b);
  max [ d1; d2; d3; d4; ]

| Return e ->
  let depth = code_right ctx e in
  write ctx (Storer (-3));
  write ctx CReturn;
  depth

| Empty -> 0


and code_decl ctx = function
| Function f ->
  let f_label = match find ctx f.name with 
  | FunLable l -> l
  | _ -> failwithf "function %s does not appear in name environment" f.name ()
  in
  write ctx (Label f_label);
  let var_count = List.length f.vars in
  let arg_names = f.args
  |> List.mapi ~f:(fun i (v : var_decl) -> (v.name, Local (-2 - i)))
  |> String.Map.of_alist_exn
  in
  let var_names = f.vars
  |> List.mapi ~f:(fun i (v : var_decl) -> (v.name, Local i))
  |> String.Map.of_alist_exn
  in
  let local_names = merge arg_names var_names 
    "local variable shadows arguments" in
  let names = merge ctx.names local_names 
    "local variable or argument shadows global" in
  let out = CodeGen.empty () in
  let depth = code_stmt { out; names } f.block in
  let frame_size = var_count + depth in

  write ctx (Enter frame_size);
  write ctx (CAlloc (List.length f.vars));
  CodeGen.append ctx.out out;
  write ctx CReturn;
      
| Variable _ ->
  (* We need to collect all globals at the start anyway *)
  ()

let code_program declarations =
  let globals = declarations
  |> List.filter_map ~f:(function Variable v -> Some v | _ -> None)
  in
  let functions = declarations
  |> List.filter_map ~f:(function Function f -> Some f | _ -> None)
  in
  let global_names = globals
  |> List.mapi ~f:(fun i (v : var_decl) -> (v.name, Global (i + 3)))
  |> String.Map.of_alist_exn
  in
  let function_names = functions
  |> List.map ~f:(fun (f: func_decl) -> (f.name, FunLable (new_label ())))
  |> String.Map.of_alist_exn
  in
  let names = merge global_names function_names 
    "name collision: global variable vs function `%s`" in
  let out = CodeGen.empty () in
  let ctx = { names; out } in
  let k = List.length globals in
  let main_label = match find ctx "main" with 
  | FunLable l -> l
  | _ -> failwith "No function `main` defined"
  in

  write ctx (Enter (k + 4));
  write ctx (CAlloc (k + 1));
  write ctx CMark;
  write ctx (Loadcl main_label);
  write ctx Call;
  write ctx (Slide k);
  write ctx Halt;

  functions |> List.iter ~f:(fun f -> code_decl ctx (Function f));
  CodeGen.to_string ctx.out

(* Compile a full program *)
let compile text =
  let ast = parse_program text in
  eprintf "/* Ast: \n";
  ast
  |> List.iter ~f:(fun d ->
    d 
    |> sexp_of_decl 
    |> Sexp.output_hum Out_channel.stderr
  );
  eprintf "\n*/\n\n%!";
  code_program ast |> print_endline
