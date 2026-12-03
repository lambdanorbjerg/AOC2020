
open Printf

let args = 
In_channel.input_all stdin |> 
  String.split_on_char '\n' |>
  List.map (int_of_string);;

let () = 
  let solution = solver args
  in List.iter (fun (Pair (k, v))  -> printf "%d, %d; \n" k v ) solution
