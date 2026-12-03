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
    match Int.compare x1 x2 with
      | 0 -> Int.compare y1 y2
      | x -> x
  ;;
  
  (* let equal (a: t) (b: t) =
    let (x1,y1) = a in
    let (x2,y2) = b in
    Int.(equal x1 y1 && equal x2 y2) *)
end


(* module Rect = struct
  type t = Coord.t * Coord.t

  (* let x (rect: t) =
    let ((x, _), _) = rect in x
  ;;
  let y (rect: t) =
    let ((_, y), _) = rect in y
  ;;
  let maxX (r: t) =
    r |> snd |> fst
  ;;
  let maxY (r: t) =
    r |> snd |> snd
  ;; *)
  let top_left (r: t) =
    r |> fst
  ;;
  let top_right (r: t) =
    (maxX r, y r)
  ;;
  let btm_left (r: t) =
    (x r, maxY r)
  ;;
  let btm_right (r: t) =
    (maxX r, maxY r)
  ;;

  let rot (r: t) n =
    ((x r + n, y r), ())
  ;;

  let rotations (r: t) =
    [
      (x r + 1, )
    ]
  ;;

  let to_string (r: t) =
    let ((x, y), (w, h)) = r in
    Printf.sprintf "(%i, %i), (%i, %i)" x y w h
  ;;
end *)

(* module Rect = struct
  module S = Set.Make(Int)
  type t = S.t
end *)


module CoordSet = struct
  include Set.Make(Coord)

  let min_x r =
    fold (fun (x,_) acc -> Int.min x acc) r (r |> choose |> fst)
  ;;
  let max_x r =
    fold (fun (x,_) acc -> Int.max x acc) r (r |> choose |> fst)
  ;;
  let min_y r =
    fold (fun (_,y) acc -> Int.min y acc) r (r |> choose |> snd)
  ;;
  let max_y r =
    fold (fun (_,y) acc -> Int.max y acc) r (r |> choose |> snd)
  ;;
end ;;

let coord_set_to_string r =
  r |> Seq.map (fun (x,y) -> Printf.sprintf "(%i, %i)" x y) |> List.of_seq |> String.concat ", "
;;


type comparison_result = EQ | GT | LT

let as_comparison_result x =
  if x < 0 then LT
  else if x = 0 then EQ
  else GT
;;



let rotations (r: CoordSet.t) =
  (* rotation: the points of the rect move along the edges of the rect. if they reach a corner they change direction *)
  let min_x, min_y, max_x, max_y = CoordSet.(min_x r, min_y r, max_x r, max_y r) in
  assert ((max_x - min_x) = (max_y - min_y)) ;  (* same len in both dirs *)
  let type pos = TopLeft | TopMiddle | TopRight | LeftMiddle | RightMiddle | BottomLeft | BottomMiddle | BottomRight in
  let pos (x,y) =
    (* if (x,y) = (min_x, min_y) then TopLeft
    else if  *)
      match (
        Int.compare x min_x |> as_comparison_result,
        Int.compare x max_x |> as_comparison_result,
        Int.compare y min_y |> as_comparison_result,
        Int.compare y max_y |> as_comparison_result
      ) with
      | (EQ, _, EQ, _) ->
        (* at minX and minY *)
        TopLeft
      | (GT, LT, EQ, _) ->
        (* at minY, but between minX and maxX *)
        TopMiddle
      | (_, EQ, EQ, _) ->
        (* at maxX and minY *)
        TopRight
      | (EQ, _, _, EQ) ->
        (* at minX and maxY *)
        BottomLeft
      | (GT, LT, _, EQ) ->
        (* at maxY and between minX and maxX *)
        BottomMiddle
      | (_, EQ, _, EQ) ->
        (* at maxX and maxY *)
        BottomRight
      | (EQ, _, GT, LT) ->
        (* at minX and between minY and maxY *)
        LeftMiddle
      | (_, EQ, GT, LT) ->
        (* at maxX and between minY and maxY *)
        RightMiddle
      | (a, b, c, d) -> (
        let t = function
          | EQ -> "EQ"
          | LT -> "LT"
          | GT -> "GT"
        in
        failwith (Printf.sprintf "pos=(%i, %i); min=(%i, %i); max=(%i, %i); cmp= %s, %s, %s, %s" x y min_x min_y max_x max_y (t a) (t b) (t c) (t d))
      )
  in
  let rot1 (r: CoordSet.t) =
    r |> CoordSet.map (fun (x,y) ->
      match pos (x,y) with
        | TopLeft | TopMiddle -> (x+1, y)
        | TopRight | RightMiddle -> (x, y+1)
        | BottomRight | BottomMiddle -> (x-1, y)
        | BottomLeft | LeftMiddle -> (x, y-1)
    )
  in
  let rec imp acc = function
    | 0 -> acc
    | n -> imp (rot1 (List.hd acc) :: acc) (n-1)
  in
  imp [r] (max_x - min_x) |> List.to_seq
;;


let all_squares (map: tile array array): CoordSet.t Seq.t =
  let map_size = Array.length map in
  let is_valid (r: CoordSet.t) =
    r |> CoordSet.for_all (fun (x,y) -> x >= 0 && y < map_size)
  in
  let indices = Seq.init map_size (fun x -> x) in
  Seq.product indices indices
    |> Seq.flat_map (fun (x,y) ->
      (* compute, for pos, the seq of all square rects growing from it *)
      let x_rem = map_size - x - 1 in
      let y_rem = map_size - y - 1 in
      let rem = Int.min x_rem y_rem in
      Seq.init rem (fun x -> x+1) |> Seq.map (fun i -> (
        CoordSet.of_list [
          (x,y);
          (x, y+i);
          (x+i, y);
          (x+i, y+i)
        ]
      ))
    )
    |> Seq.filter is_valid
;;



let imp all_squares f map =
  (* dump_map map ; *)
  let is_tree (x,y) = map.(x).(y) = Tree in
  let check r =
    r |> CoordSet.for_all (is_tree)
    (* is_tree (Rect.top_left r) && is_tree (Rect.top_right r) && is_tree (Rect.btm_left r) && is_tree (Rect.btm_right r) *)
  in
  let module CoordSetSet = Set.Make(CoordSet) in
  map |> all_squares |> Seq.flat_map f |> Seq.fold_left (fun seen r ->
    (* acc + if check r then 1 else 0 *)
    if check r then (
      (* Printf.printf "# %s\n" (r |> CoordSet.to_seq |> coord_set_to_string) ; *)
      CoordSetSet.add r seen
    ) else seen
  ) CoordSetSet.empty
  |> CoordSetSet.cardinal
;;


(* module Coord = struct
  type t = int * int
  let compare (x1, y1) (x2, y2) =
    match Int.compare x1 x2 with
    | 0 -> Int.compare y1 y2
    | c -> c
end

module CoordSet = Set.Make (Coord) *)

let () =
  (* let s = CoordSet.of_list [(0,0); (0,4); (4,0); (4,4)] in
  s |> CoordSet.cardinal |> Printf.printf "#s: %i\n" ;
  s |> CoordSet.to_seq |> coord_set_to_string |> Printf.printf "%s\n" ; *)
  Seq.init 10 (fun i -> Printf.sprintf "input%i.txt" (i+1))
  |> Seq.map read_lines
  |> Seq.iter (fun input ->
    let map = parse_input input in
    map |> imp all_squares Seq.singleton |> Printf.printf "Pt01: %i\n%!" ;
    (* map |> imp all_squares rotations |> Printf.printf "Pt02: %i\n%!" ; *)
  ) ;
  Seq.init 8 (fun i -> Printf.sprintf "inputB%i.txt" (i+1))
  |> Seq.map read_lines
  |> Seq.iter (fun input ->
    let map = parse_input input in
    (* map |> imp all_squares Seq.singleton |> Printf.printf "Pt01: %i\n%!" ; *)
    map |> imp all_squares rotations |> Printf.printf "Pt02: %i\n%!" ;
  ) ;
  
  let input = read_lines "input.txt" in
  let map = parse_input input in
  map |> imp all_squares Seq.singleton |> Printf.printf "Pt01: %i\n%!" ;
  map |> imp all_squares rotations |> Printf.printf "Pt02: %i\n%!" ;
;;
