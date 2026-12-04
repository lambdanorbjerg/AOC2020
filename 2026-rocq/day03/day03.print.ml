

open Printf

let rec args (lineNumber : int) = 
  match In_channel.input_line stdin with
  | Some line -> Seq.append 
                  (Seq.mapi (fun i c -> if c == '#' then Pair (lineNumber, i) else Pair (-10, -10)) (String.to_seq line)) 
                  (args (lineNumber + 1 ))
  | None -> Seq.empty
;;

let nice () = 
  (args 0) 
  |> Seq.filter(fun (Pair (a,b)) -> a <> -10) 
  |> List.of_seq
  |> List.iter (fun (Pair (k, v)) -> printf "%d, %d; \n" k v )
;;

let ()  = 
  (args 0) 
  |> Seq.filter(fun (Pair (a,b)) -> a <> -10) 
  |> List.of_seq 
  |> squaresForrest
  |> printf "%d \n"
;;