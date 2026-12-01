let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;



type order = Asc | Desc ;;

let imp order input =
  let module S = Set.Make(Int) in
  let count n =
    let rec imp acc = function
      | [] -> acc
      | x::xs -> imp (acc + if x = n then 1 else 0) xs
    in
    imp 0 input
  in
  input
    |> S.of_list
    |> S.to_list
    |> List.sort (match order with
      | Asc -> fun a b -> count a - count b
      | Desc -> fun a b -> count b - count a)
    |> List.take 3
    |> List.fold_left ( * ) 1
;;


let pt01 = imp Desc ;;
let pt02 = imp Asc ;;


let () =
  let input = read_lines "input.txt" |> List.map int_of_string in
  input |> pt01 |> Printf.printf "Pt01: %i\n" ;
  input |> pt02 |> Printf.printf "Pt02: %i\n" ;
;;
