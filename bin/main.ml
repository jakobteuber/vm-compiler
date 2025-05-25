open Compiler

let read_file name = 
  let f = In_channel.open_text name in 
  let rec helper acc = 
    let line = In_channel.input_line f in 
    match line with 
    | Some l -> helper (l::acc)
    | None -> acc
    in 
  helper []
      |> List.rev 
      |> String.concat ""


let () = 
  let usage = " [language] [file]" in 
  let arg_len = Array.length Sys.argv in
  if arg_len == 3 then 
    let language = Array.get Sys.argv 1 in
    let filename = Array.get Sys.argv 2 in 
    let text = read_file filename in 
    match String.lowercase_ascii language with
    | "puf" -> print_endline (PufCompiler.compile text)
    | _ -> failwith ("bad language: " ^ language)
  else
    print_string (Array.get Sys.argv 0);
    print_endline usage;
