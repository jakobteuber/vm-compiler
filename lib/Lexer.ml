open Core
open Angstrom
open Angstrom.Let_syntax

let whitespace = take_while Char.is_whitespace
 
let lex p =
  let* r = p in 
  let* _ = whitespace in
  return r
   
let lex_str s = 
  lex (string s) 
  <?> (Printf.sprintf "expecting `%s`" s)
 
let identifier keywords = (
  let* id = lex (take_while1 Char.is_alphanum) in 
  let is_keyword = List.mem keywords ~equal:String.equal in 
  if is_keyword id then 
    fail "keywords cannot be identifiers" 
  else
    return id 
) <?> "expected identifier"
 
let number = (
  let* lit = lex (take_while1 Char.is_digit) in  
  return (Int.of_string lit) 
) <?> "expected number literal"
 
let lex_choice list = 
  list 
  |> List.map ~f:lex_str 
  |> choice