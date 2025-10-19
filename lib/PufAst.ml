open Core 
open Sexplib.Std

type expr = 
  | Const of int 
  | Var of string
  | Unary of (string * expr) 
  | Binary of (string * expr * expr)
  | If of (expr * expr * expr)
  | FunApply of (expr list) 
  | FunDef of (string list * expr)
  | Let of (string * expr * expr)
  | LetRec of ((string * expr) list * expr)
[@@deriving sexp, compare] 