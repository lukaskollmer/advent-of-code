let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;



type trace = Empty | Unknown | Vertical | Horizontal | BottomToRight | BottomToLeft | TopToRight | TopToLeft ;;

let trace_of_char = function
  | '#' -> Empty
  | '.' -> Unknown
  | '|' -> Vertical
  | '-' -> Horizontal
  | 'F' -> BottomToRight
  | '7' -> BottomToLeft
  | 'L' -> TopToRight
  | 'J' -> TopToLeft
  | _ -> failwith "invalid input"
;;



let parse_input lines =
  let h = List.length lines in
  let w = String.length (List.hd lines) in
  assert (lines |> List.to_seq |> Seq.map String.length |> Seq.for_all ((=) w)) ;
  lines
    |> List.to_seq
    |> Seq.map (fun line ->
      line |> String.to_seq |> Seq.map trace_of_char |> Array.of_seq
    )
    |> Array.of_seq
;;



let map_copy map =
  let m = Array.length map in
  Array.init_matrix m m (fun x y -> map.(x).(y))
;;

let string_of_trace = function
  | Empty -> "#"
  | Unknown -> "."
  | Vertical -> "│"
  | Horizontal -> "─"
  | BottomToRight -> "┌"
  | BottomToLeft -> "┐"
  | TopToRight -> "└"
  | TopToLeft -> "┘"
;;

let map_dump map =
  map |> Array.iter (fun row ->
    row |> Array.to_seq |> Seq.map string_of_trace |> List.of_seq |> String.concat "" |> print_endline ;
  )
;;


let range_incl l u =
  Seq.unfold (fun x -> if x > u then None else Some (x, x+1)) l
;;

let range_excl l u =
  Seq.unfold (fun x -> if x >= u then None else Some (x, x+1)) l
;;


let map_dump2 m1 m2 =
  let s row =
    row |> Array.to_seq |> Seq.map string_of_trace |> List.of_seq |> String.concat ""
  in
  let len = Array.length m1 in
  let indices = range_excl 0 len in
  let divergences = Seq.product indices indices
    |> Seq.filter_map (fun (x,y) -> if m1.(y).(x) <> m2.(y).(x) then Some (x,y) else None)
    |> List.of_seq
  in
  let m3 = Array.init_matrix len len (fun y x ->
    if List.mem (x,y) divergences then "X" else (string_of_trace m1.(y).(x))
  ) in
  indices |> Seq.iter (fun y ->
    let r1, r2, r3 = m1.(y), m2.(y), m3.(y) in
    Printf.printf "%s     %s     %s\n%!" (s r1) (s r2) (r3 |> Array.to_list |> String.concat "") ;
  ) ;
;;


let neighbours (x,y) = (
  (x-1, y), (* left *)
  (x+1, y), (* right *)
  (x, y-1), (* top *)
  (x, y+1)  (* bottom *)
) ;;


type tri_state = Yes | No | Maybe ;;

let connects_right = function
  | Horizontal | BottomToRight | TopToRight -> Yes
  | Empty | Vertical | BottomToLeft | TopToLeft -> No
  | Unknown -> Maybe
;;

let connects_left = function
  | Horizontal | BottomToLeft | TopToLeft -> Yes
  | Empty | Vertical | BottomToRight | TopToRight -> No
  | Unknown -> Maybe
;;

let connects_up = function
  | Vertical | TopToLeft | TopToRight -> Yes
  | Empty | Horizontal | BottomToLeft | BottomToRight -> No
  | Unknown -> Maybe
;;

let connects_down = function
  | Vertical | BottomToLeft | BottomToRight -> Yes
  | Empty | Horizontal | TopToLeft | TopToRight -> No
  | Unknown -> Maybe
;;


(* let trace_of_char = function
  | '#' -> Empty
  | '.' -> Unknown
  | '|' -> Vertical
  | '-' -> Horizontal
  | 'F' -> BottomToRight
  | '7' -> BottomToLeft
  | 'L' -> TopToRight
  | 'J' -> TopToLeft
  | _ -> failwith "invalid input"
;; *)

let guess_tile ((l,r,t,b) as ns) (x,y) =
  let l, r, t, b = (
    connects_right l,
    connects_left r,
    connects_down t,
    connects_up b
  ) in
  if l = Yes && r = Yes then
    Horizontal
  else if t = Yes && b = Yes then
    Vertical
  else if l = No && t = No && r <> No && b <> No then
    (* top-left edge of a connection *)
    BottomToRight
  else if r = No && t = No && l <> No && b <> No then
    (* top-right edge of a connection *)
    BottomToLeft
  else if l = No && b = No && r <> No && t <> No then
    (* bottom-left edge of a connection *)
    TopToRight
  else if r = No && b = No && l <> No && t <> No then
    (* bottom-right edge of a connection *)
    TopToLeft
  else if t = Yes && l = No && b = No && r <> No then
    TopToRight
  else if l = Yes && b = Yes then
    BottomToLeft
  else if l = No && r = No then
    Vertical
  else if t = No && b = No then
    Horizontal
  else if t = Yes && l = Yes then
    TopToLeft
  else if t = Yes && r = Yes then
    TopToRight
  else if b = Yes && l = Yes then
    BottomToLeft
  else if b = Yes && r = Yes then
    BottomToRight
  else if (l = Yes || r = Yes) && t = No && b = No then
    (* left or right one can connect to us, but top and btm cannot *)
    Horizontal
  else if (t = Yes || b = Yes) && l = No && r = No then
    (* top or btm one can connect to us, but left and right cannot *)
    Vertical
  else
    Unknown
;;

let guess_tile' ((l,r,t,b) as ns) (x,y) =
  let l, r, t, b = (
    connects_right l,
    connects_left r,
    connects_down t,
    connects_up b
  ) in
  match l, r, t, b with
  | Yes, Yes, _, _ -> Horizontal
    | _, _, Yes, Yes -> Vertical
    
    | No, (Yes|Maybe), No, (Yes|Maybe) -> BottomToRight
    | No, (Yes|Maybe), (Yes|Maybe), No -> TopToRight
    | (Yes|Maybe), No, No, (Yes|Maybe) -> BottomToLeft
    | (Yes|Maybe), No, (Yes|Maybe), No -> TopToLeft

    (* | Yes, _, No, No | _, Yes, No, No -> Horizontal
    | No, No, Yes, _ | No, No, _, Yes -> Horizontal *)

    | Yes, _, Yes, _ -> TopToLeft
    | Yes, _, _, Yes -> BottomToLeft
    | _, Yes, Yes, _ -> TopToRight
    | _, Yes, _, Yes -> BottomToRight

    | No, No, _, _ -> Vertical
    | _, _, No, No -> Horizontal
    
    | _ -> Unknown
;;


let pt01 (map: trace array array) =
  let size = Array.length map in
  let indices = range_excl 0 size in
  let tile_at m (x,y) =
    let is_valid = x >= 0 && y >= 0 && x < size && y < size in
    if not is_valid then Empty else m.(y).(x)
  in
  let rec deduce map guess_tile () =
    let tile_at = tile_at map in
    let diff_count = Seq.product indices indices |> Seq.fold_left (fun acc ((x,y) as pos) ->
      match tile_at pos with
        | Unknown -> (
          let neighbours =
            let (l,r,t,b) = neighbours pos in
            tile_at l, tile_at r, tile_at t, tile_at b
          in
          match guess_tile neighbours pos with
            | Unknown -> acc (* no change *)
            | t -> (
              map.(y).(x) <- t ;
              acc + 1
            )
        )
        | _ -> acc
    ) 0 in
    match diff_count with
      | 0 -> ()
      | _ -> deduce map guess_tile ()
  in
  let m1 = map_copy map in
  let m2 = map_copy map in
  deduce m1 guess_tile () ;
  deduce m2 guess_tile' () ;
  Printf.printf "\n%!" ;
  if size < 40 then 
    map_dump2 m1 m2
  else
    map_dump m1 ;

  let base_print_time = function
    | Vertical -> 2
    | Horizontal -> 3
    | BottomToRight -> 5
    | BottomToLeft -> 7
    | TopToRight -> 11
    | TopToLeft -> 13
    | _ -> 0
  in
  
  let pos_factor (x,y) =
    1 + y + 1000 * x
  in

  let print_time pos =
    base_print_time m1.(snd pos).(fst pos) * pos_factor pos
  in

  Seq.product indices indices |> Seq.map (fun pos -> print_time pos) |> Seq.fold_left (+) 0
;;


let () =
  Printexc.record_backtrace true ;
  let check file result =
    let x = file |> read_lines |> parse_input |> pt01 in
    assert (x = result)
  in
  check "input1.txt" 290521 ;
  check "input2.txt" 50104 ;
  check "input3.txt" 1853455 ;
  let input = "input.txt" |> read_lines |> parse_input in
  input |> pt01 |> Printf.printf "pt01: %i\n%!" ;
  (* input |> pt02 |> Printf.printf "pt02: %s\n%!" ; *)
;;