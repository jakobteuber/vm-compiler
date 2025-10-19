open Core

let help name = 
  Printf.eprintf "Usage: %s [language] [file]\n" name;
  Printf.eprintf " Languages:\n";
  Printf.eprintf "   c       - a simple C-like language\n";
  Printf.eprintf "   puf-cbv - a simple functional language with call by value semantics\n";
  Printf.eprintf "   puf-cbn - a simple functional language with call by need semantics\n";
  Printf.eprintf "\n";
  Printf.eprintf " See: \n"
;;

let main (): unit = 
  let args = Sys.get_argv () in
  let arg_len = Array.length args in
  let get_arg = Array.get args in
  let prog_name = get_arg 0 in
  if arg_len = 3 then 
    let language = get_arg 1 |> String.lowercase in
    let filename = get_arg 2 in 
    let text = In_channel.read_all filename in 
    match language with
    | "puf-cbv" -> Compiler.PufCompiler.compile false text
    | "puf-cbn" -> Compiler.PufCompiler.compile true text
    | "c" -> Compiler.CCompiler.compile text
    | _ -> 
      Printf.printf "No language: `%s`\n\n" language;
      help prog_name;
  else
    help prog_name;
  ;;




let () = main();
  
