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


module H = Hashtbl.Make(Char) ;;

let pt02 input =
  let bank = H.create (List.length waypoints) in
  let inc wpt =
    match H.find_opt bank wpt with
      | None -> H.add bank wpt 1
      | Some n -> H.replace bank wpt (n+1)
  in
  let dec wpt =
    match H.find_opt bank wpt with
      | None -> ()
      | Some 1 -> H.remove bank wpt
      | Some n -> H.replace bank wpt (n-1)
  in
  input |> String.iter inc;
  let find_max cur =
    H.fold (fun wpt allowance acc ->
      if allowance <= 0 then acc else
      let dist = distance cur wpt in
      match acc with
        | None -> Some (wpt, dist)
        | Some (k', d') -> if dist > d' then Some (wpt, dist) else acc
    ) bank None |> Option.get
  in
  let rec imp new_path cur dist =
    if H.length bank = 0 then (new_path, dist) else (
      let (nxt, _) = find_max cur in
      dec nxt ;
      imp (new_path @ [nxt]) nxt dist
    )
  in
  let (new_path, dist) = imp [] 'r' 0 in
  new_path |> List.to_seq |> String.of_seq |> pt01
;;


let () =
  let input = read_lines "input.txt" |> List.hd in
  input |> pt01 |> Printf.printf "Pt01: %i\n%!" ;
  input |> pt02 |> Printf.printf "Pt02: %i\n%!" ;
;;
