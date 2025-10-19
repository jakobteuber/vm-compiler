open Core

let new_label =
  let counter = ref 1 in
  fun () ->
    let n = !counter in
    incr counter;
    Printf.sprintf "L%d" n

let merge a b msg = 
  Map.merge a b ~f:(fun ~key -> function 
  | `Left v -> Some v 
  | `Right v -> Some v 
  | `Both _ -> failwithf "%s: `%s`" msg key ()
  )