let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;


let num_waypoints = 6 ;;


let distance =
  let module H = Hashtbl.Make(struct
    type t = char * char
    let equal ((x1,y1): (char*char)) ((x2,y2): (char*char)) = x1 = x2 && y1 = y2
    let hash ((x,y): (char*char)) = 1 lxor (int_of_char x) lxor 2 lxor (int_of_char y)
  end) in
  let waypoints = ['r'; 'o'; 'y'; 'g'; 'b'; 'v'] in
  let h = H.create (List.length waypoints) in
   waypoints |> List.iteri (fun idx1 wpt1 ->
    waypoints |> List.iteri (fun idx2 wpt2 ->
      let dist = if idx2 > idx1 then
        idx2 - idx1
      else
        (num_waypoints - idx1) + idx2 in
      H.add h (wpt1,wpt2) dist
    )
  ) ;
  fun wpt1 wpt2 -> H.find h (wpt1,wpt2)
;;



let pt01 input =
  String.fold_left (fun (cur,dis) nxt ->
    (nxt, dis + distance cur nxt)
  ) ('r', 0) (input) |> snd
;;


let pt02 input =
  let module H = Hashtbl.Make(Char) in
  (* mapping of waypoints to # remaining occurrences *)
  let bank = H.create num_waypoints in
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
  let rec imp cur dist =
    if H.length bank = 0 then dist else (
      let (nxt, dist') = find_max cur in
      dec nxt ;
      imp nxt (dist + dist')
    )
  in
  imp 'r' 0
;;


let () =
  let input = read_lines "input.txt" |> List.hd in
  input |> pt01 |> Printf.printf "Pt01: %i\n%!" ;
  input |> pt02 |> Printf.printf "Pt02: %i\n%!" ;
;;
