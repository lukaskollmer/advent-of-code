let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;


type tile = Ground | Tree ;;


let tile_of_char = function
  | '.' -> Ground
  | '#' -> Tree
  | _ -> failwith "invalid input"
;;


let parse_input input =
  let w = input |> List.hd |> String.length in
  let h = input |> List.length in
  (* Printf.printf "w: %i; h: %i\n" w h ; *)
  assert (w = h) ;
  Array.init_matrix h w (fun x y -> tile_of_char (x |> List.nth input).[y])
;;

let dump_map map =
  map |> Array.iter (fun row ->
    row |> Array.iter (fun t ->
      Printf.printf "%c" (match t with Ground -> '.' | Tree -> '#')
    ) ;
    Printf.printf "\n" ;
  )
;;



module Coord = struct
  type t = int * int

  let compare (a: t) (b: t) =
    let (x1,y1) = a in
    let (x2,y2) = b in
    match Int.compare x1 y1 with
      | 0 -> Int.compare x2 y2
      | x -> x
  ;;
  
  let equal (a: t) (b: t) =
    let (x1,y1) = a in
    let (x2,y2) = b in
    Int.(equal x1 y1 && equal x2 y2)
  
  (* let to_string (a,b,c) = Printf.sprintf "(%s, %s, %s)" (Elt.to_string a) (Elt.to_string b) (Elt.to_string c) ;; *)

  (* let of_string s =
    let nth = List.nth (String.split_on_char ',' s) in
    Elt.(of_string (nth 0), of_string (nth 1), of_string (nth 2)) *)
end


module Rect = struct
  type t = Coord.t * Coord.t

  let x (rect: t) =
    let ((x, _), _) = rect in x
  ;;
  let y (rect: t) =
    let ((_, y), _) = rect in y
  ;;
  let width (rect: t) =
    let (_, (width, _)) = rect in width
  ;;
  let height (rect: t) =
    let (_, (_, height)) = rect in height
  ;;
  let maxX (rect: t) =
    let ((x, _), (width, _)) = rect in x + width
  ;;
  let maxY (rect: t) =
    let ((_, y), (_, height)) = rect in y + height
  ;;
  let top_left (rect: t) =
    fst rect
  ;;
  let top_right (rect: t) =
    (maxX rect, y rect)
  ;;
  let btm_left (rect: t) =
    (x rect, maxY rect)
  ;;
  let btm_right (rect: t) =
    (maxX rect, maxY rect)
  ;;

  let to_string (r: t) =
    let ((x, y), (w, h)) = r in
    Printf.sprintf "(%i, %i), (%i, %i)" x y w h
  ;;
end


let pt01 map =
  (* dump_map map ; *)
  let map_size = Array.length map in
  let is_valid r =
    let res = Rect.(x r >= 0 && y r >= 0 && maxX r < map_size && maxY r < map_size) in (* TODO unpack here once and compute by hand??? *)
    (* if not res then (
      Printf.printf "NOT VALID %s\n" (Rect.to_string r)
    ) else (
      Printf.printf "VALID %s\n" (Rect.to_string r)
    ) ; *)
    res
  in
  let all_squares: Rect.t Seq.t =
    let indices = Seq.init map_size (fun x -> x) in
    Seq.product indices indices
      |> Seq.flat_map (fun (x,y) ->
        (* compute, for pos, the seq of all square rects growing from it *)
        (* let xs = indices |> Seq.drop (x+1) in
        let ys = indices |> Seq.drop (y+1) in *)
        let x_rem = map_size - x - 1 in
        let y_rem = map_size - y - 1 in
        let rem = min x_rem y_rem in
        (* Printf.printf "(%i, %i) rem = %i\n" x y rem ; *)
        Seq.init rem (fun x -> x+1) |> Seq.map (fun i -> ((x,y), (i, i)))
      )
      |> Seq.filter is_valid
  in
  (* all_squares |> Seq.iter (fun r ->
    Printf.printf "%s\n" (Rect.to_string r)
  ) ; *)
  let is_tree (x,y) = map.(x).(y) = Tree in
  let check r =
    is_tree (Rect.top_left r) && is_tree (Rect.top_right r) && is_tree (Rect.btm_left r) && is_tree (Rect.btm_right r)
  in
  all_squares |> Seq.fold_left (fun acc r ->
    (* acc + if check r then 1 else 0 *)
    acc + if check r then (
      (* Printf.printf "yes %s\n" (Rect.to_string r); *)
      1
    ) else 0
  ) 0
;;


let () =
  let input = read_lines "input.txt" in
  let map = parse_input input in
  map |> pt01 |> Printf.printf "Pt01: %i\n%!" ;
  (* input |> pt02 |> Printf.printf "Pt02: %i\n%!" ; *)
  (* Seq.init 10 (fun i -> Printf.sprintf "input%i.txt" (i+1))
    |> Seq.map read_lines
    |> Seq.iter (fun input ->
      let map = parse_input input in
      map |> pt01 |> Printf.printf "Pt01: %i\n\n%!" ;
    ) ; *)
;;
