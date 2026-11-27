
open Printf

let parse (str: string) = 
  match str.[0] with
  | 'L' -> L (int_of_string (List.nth (String.split_on_char 'L' str) 1) )
  | 'R' -> R (int_of_string (List.nth (String.split_on_char 'R' str) 1) )
  | _ -> L 0
;;

let args = 
  In_channel.input_all stdin |> 
   String.split_on_char '\n' |>
   List.map (parse)

let () = 
  let State (endDir, endRots) = 
    foldAdvance (State (50, 0)) args 
  in printf "%d %d \n" endRots (List.length args)
