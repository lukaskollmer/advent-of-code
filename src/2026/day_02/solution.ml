let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;

let waypoints = ['r'; 'o'; 'y'; 'g'; 'b'; 'v'] ;;


let distance cur nxt =
  let cur' = List.find_index ((=) cur) waypoints |> Option.get in
  let nxt' = List.find_index ((=) nxt) waypoints |> Option.get in
  let dis = if nxt' > cur' then
    nxt' - cur'
  else
    ((List.length waypoints) - cur') + nxt' + 0
  in
  (* Printf.printf "%c -> %c = %i\n" cur nxt dis ; *)
  dis
;;


let pt01 input =
  String.fold_left (fun (cur,dis) nxt ->
    (nxt, dis + distance cur nxt)
  ) ('r', 0) (input) |> snd
;;


let () =
  let input = read_lines "input.txt" |> List.hd in
  input |> pt01 |> Printf.printf "Pt01: %i\n" ;

  (* let inputs = ["obbvb"; "roygbv"; "vbgyor"; "vvvvvv"] in
  inputs |> List.iter (fun input -> 
    input |> pt01 |> Printf.printf "%i\n\n"
  ) ; *)
;;
