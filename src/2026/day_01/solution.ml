let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;


let last n l =
  List.drop (List.length l - n) l
;;

let imp input =
  let module H = Hashtbl.Make(Int) in
  let module S = Set.Make(Int) in
  let h = H.create (List.length input) in
  input |> List.iter (fun n ->
    let c = (match H.find_opt h n with Some n -> n | None -> 0) + 1 in
    H.add h n c ;
  ) ;
  let count n =
    H.find h n
  in
  let sorted_by_occ = input
    |> S.of_list
    |> S.to_list
    |> List.sort (fun a b -> count b - count a)
  in
  let top3 = sorted_by_occ |> List.take 3 |> List.fold_left ( * ) 1 in
  let btm3 = sorted_by_occ |> last 3 |> List.fold_left ( * ) 1 in
  (top3, btm3)
;;


let () =
  let input = read_lines "input.txt" |> List.map int_of_string in
  let (top, btm) = imp input in
  top |> Printf.printf "Pt01: %i\n" ;
  btm |> Printf.printf "Pt02: %i\n" ;
;;
