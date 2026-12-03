open Printf

let char_to_color (c : char) =
  match c with
  | 'r' -> R
  | 'o' -> O
  | 'y' -> Y
  | 'g' -> G
  | 'b' -> B
  | 'v' -> V
  |_ -> R
;;
  
  let args = 
In_channel.input_all stdin |> 
  String.to_seq 
  |> List.of_seq 
  |> 
  List.map (char_to_color);;

let () = 
  let solution = solver' args
  in printf "%d \n" solution