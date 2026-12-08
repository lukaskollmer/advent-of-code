let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;


let parse_input lines =
  let nth = List.nth lines in
  let seed = nth 0 |> String.take_last_while ((<>) ' ') in
  let start = nth 1 |> String.take_last_while ((<>) ' ') in
  let length = nth 2 |> String.take_last_while ((<>) ' ') in
  (seed, int_of_string start, int_of_string length)
;;


let rev_string s =
  (* ewwww *)
  s |> String.to_seq |> List.of_seq |> List.rev |> List.to_seq |> String.of_seq
;;


let pt01 (seed, start, length) =
  let rec step n pw =
    let pw = pw ^ (String.sub pw (n-1) n |> rev_string) in
    if String.length pw >= start + length - 1 then
      String.sub pw (start-1) length
    else
      step (n+1) pw
  in
  step 1 seed
;;


let () =
  Printexc.record_backtrace true ;
  let input = "input.txt" |> read_lines |> parse_input in
  input |> pt01 |> Printf.printf "pt01: %s\n%!" ;
;;