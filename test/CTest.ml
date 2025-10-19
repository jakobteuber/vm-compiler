open! Core 
open Compiler.CCompiler
open Compiler.CAst

let%test_unit "atom" =
  [%test_eq: expr]
  (parse_expr "0")
  (Const 0)

let%test_unit "binary assoc" =
  [%test_eq: expr]
  (parse_expr "1 + 3 * 3 == 9")
  (Binary("==", 
    Binary("+", 
      Const 1, 
      Binary("*", Const 3, Const 3)),
    Const 9))

let%test_unit "prefix and postfix" =
  [%test_eq: expr]
  (parse_expr "++r--")
  (Unary("++x", Unary("x--", Var "r")))

let%test_unit "function call 1" =
  [%test_eq: expr]
  (parse_expr "2 - atan2(0, 1)")
  (Binary("-", 
    Const 2, 
    FunCall(Var "atan2", [
      Const 0;
      Const 1])))

let%test_unit "function call 2" =
  [%test_eq: expr]
  (parse_expr "g(0, 1, x - 2)")
  (FunCall(Var "g", [
    Const 0; 
    Const 1; 
    Binary("-", 
      Var "x", 
      Const 2)]))

let%test_unit "expr statement" =
  [%test_eq: stmt]
  (parse_stmt "g(0, 1, x - 2);")
  (Expr(FunCall(Var "g", [
    Const 0; 
    Const 1; 
    Binary("-", 
      Var "x", 
      Const 2)])))

let%test_unit "return statement" =
  [%test_eq: stmt]
  (parse_stmt "return x;")
  (Return (Var "x"))

let%test_unit "if" =
  [%test_eq: stmt]
  (parse_stmt "if (1) return x;")
  (If(Const 1, 
    Return (Var "x"), 
    Empty))

let%test_unit "if else" =
  [%test_eq: stmt]
  (parse_stmt "if (1) return x; else return y;")
  (If(Const 1, 
    Return (Var "x"), 
    Return (Var "y")))

let%test_unit "if else block" =
  [%test_eq: stmt]
  (parse_stmt "if (1) { return x; } else { return y; }")
  (If(Const 1, 
    Block [Return (Var "x")], 
    Block [Return (Var "y")]))

let%test_unit "while" =
  [%test_eq: stmt]
  (parse_stmt "while (r--);")
  (While(
    Unary("x--", Var "r"),
    Empty))

let%test_unit "do-while" =
  [%test_eq: stmt]
  (parse_stmt "do { r++; } while (r);")
  (DoWhile(
    Var "r",
    Block [
      Expr(
        Unary("x++", Var "r"))]))

let%test_unit "function" =
  [%test_eq: decl list]
  (parse_program "int g(int a, int b) { int sum; sum = a + b; return sum; }")
  [Function {
      ret = Int;
      name = "g";
      args = [{ty = Int; name = "a"}; { ty = Int; name = "b"}];
      vars = [{ty = Int; name = "sum"}];
      block = Block [
        Expr(Binary("=", 
          Var "sum", 
          Binary("+", Var "a", Var "b")));
        Return(Var "sum")];}]

let%test_unit "global var" =
  [%test_eq: decl list]
  (parse_program "int counter;")
  [Variable{ty = Int; name = "counter"}]
