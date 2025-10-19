open! Core 
open Compiler.PufCompiler
open Compiler.PufAst

let%test_unit "simple addition" = 
  [%test_eq: expr]
  (parse "3 + x")  
  (Binary("+", Const 3, Var "x"))

let%test_unit "binary assoc" =
  [%test_eq: expr]
  (parse "2 * x * x")  
  (Binary("*", Binary("*", Const 2, Var "x"), Var "x"))

let%test_unit "binary operator precedence 1" =
  [%test_eq: expr]
  (parse "3 + 2 * x ")  
  (Binary("+", Const 3, Binary("*", Const 2, Var "x")))

let%test_unit "binary operator precedence 2" =
  [%test_eq: expr]
  (parse "3 + 2 * x * x")  
  (Binary("+", Const 3, Binary("*", Binary("*", Const 2, Var "x"), Var "x")))

let%test_unit "let bindings" =
  [%test_eq: expr]
  (parse "let x = 3 in x == x") 
  (Let("x", Const 3, Binary("==", Var "x", Var "x")))

let%test_unit "simple addition" =
  [%test_eq: expr]
  (parse "3 + x") 
  (Binary("+", Const(3), Var("x")))

let%test_unit "factorial" =
  [%test_eq: expr]
  (parse "let rec fak = fun n -> if n == 0 then 1 else n * fak (n-1) in fak 5") 
  (LetRec([
    "fak",
    FunDef(["n"], If(Binary("==", Var "n", Const 0), Const 1, 
    Binary("*", Var "n", FunApply([Var "fak"; Binary("-", Var "n", Const 1)]))))
  ], 
  FunApply([Var "fak"; Const 5])))

let%test_unit "free variables 1" =
  let factorial = parse "fun n -> x + n" in 
  [%test_eq: string list]
  (free_vars factorial)
  ["x"]

let%test_unit "free variables 2" =
  let factorial = parse "fun n -> (
  let rec helper = fun acc k -> (
    if k <= 0 then 
      1
    else 
      helper (acc * k) (n - 1)
  ) in 
  helper 0 n 
)" in 
  [%test_eq: string list]
  (free_vars factorial)
  []

