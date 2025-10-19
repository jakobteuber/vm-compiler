open Core
open Sexplib.Std

type ty = 
| Int 
| Void [@@deriving sexp_of, compare]

type expr =
| Const of int
| Var of string
| Unary of (string * expr)
| Binary of (string * expr * expr)
| ArrayAccess of (expr * expr)
| Ternary of (expr * expr * expr)
| FunCall of (expr * expr list)
[@@deriving sexp_of, compare]

type stmt =
| Empty
| Expr of expr
| Return of expr
| Block of stmt list
| While of (expr * stmt)
| DoWhile of (expr * stmt)
| For of (expr * expr * expr * stmt)
| If of (expr * stmt * stmt)
[@@deriving sexp_of, compare]

type decl = 
| Variable of var_decl 
| Function of func_decl

and func_decl = {
  name: string;
  args: var_decl list;
  vars: var_decl list;
  block: stmt;
  ret: ty;
}

and var_decl = { 
  name: string; 
  ty: ty 
} 
[@@deriving sexp_of, compare]