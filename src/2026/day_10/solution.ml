let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;


type tile = Path | Crystal ;;


module Coord = struct
  type t = int * int

  let compare (a: t) (b: t) =
    let (x1,y1) = a in
    let (x2,y2) = b in
    match Int.compare x1 x2 with
      | 0 -> Int.compare y1 y2
      | x -> x
  ;;
end

module CoordSet = Set.Make(Coord) ;;


let range_excl l u =
  Seq.unfold (fun x -> if x >= u then None else Some (x, x+1)) l
;;


let dump_map m =
  m |> Array.iter (fun row ->
    row |> Array.to_seq |> Seq.map (function Path -> '.' | Crystal -> '#') |> String.of_seq |> prerr_endline ;
  )
;;

let parse_input lines =
  lines
    |> List.fold_left (fun acc line ->
      if String.is_empty line then
        (* region separator *)
        [] :: acc
      else
        match acc with
          | [] -> [[line]]
          | region::rest -> (line::region)::rest
    ) []
    |> List.rev
    |> List.map (fun lines ->
      let lines = List.rev lines in
      let h = List.length lines in
      let w = String.length (List.hd lines) in
      assert (lines |> List.map String.length |> List.for_all ((=) w)) ;
      let region = Array.make_matrix h w Crystal in
      let (robots, shelters) = Seq.product (range_excl 0 h) (range_excl 0 w) |> Seq.fold_left (fun (robots, shelters) (y,x) ->
        match (List.nth lines y).[x] with
          | '#' -> (
            region.(y).(x) <- Crystal ; robots, shelters
          )
          | '.' -> (
            region.(y).(x) <- Path ; robots, shelters
          )
          | '@' -> (
            region.(y).(x) <- Path ; (CoordSet.add (x,y) robots), shelters
          )
          | 'S' -> (
            region.(y).(x) <- Path ; robots, (CoordSet.add (x,y) shelters)
          )
          | _ -> failwith "invalid input"
      ) (CoordSet.empty, CoordSet.empty) in
      (region, robots, shelters)
    )
;;




module PriorityQueue2 = struct
  type priority = int

  type ('a) t = {
    mutable content: 'a queue
  }
  and 'a queue = Empty | Node of 'a t * (priority * 'a) * 'a t

  let empty: unit -> 'a t = fun _ -> {content = Empty}

  let fold (f: 'b -> (priority * 'a) -> 'b) (acc: 'b) (queue: 'a t): 'b =
    let rec imp acc = function
      | {content = Empty} -> acc
      | {content = Node(left, prio_elt, right)} ->
        let acc = imp acc left in
        let acc = f acc prio_elt in
        imp acc right
    in imp acc queue
  
  let size (queue: 'a t): int =
    fold (fun acc _ -> acc + 1) 0 queue

  let is_empty (queue: 'a t): bool = match queue with
    | {content = Empty} -> true
    | {content = Node(_, _, _)} -> false

  let max_depth queue =
    let rec imp = function
      | {content = Empty} -> 0
      | {content = Node(left, _, right)} -> 1 + max (imp left) (imp right)
    in imp queue

  let rec dump fmt_elem = function
    | {content = Empty} -> Printf.printf "{content=Empty}\n%!" ;
    | {content = Node(left, (prio, elt), right)} ->
      Printf.printf "{content=Node(" ;
      dump fmt_elem left ;
      Printf.printf ", (%d, %s), " prio (fmt_elem elt) ;
      Printf.printf "), " ;
      dump fmt_elem right ;
      Printf.printf ")}\n%!"

  let rec insert (_f: 'a -> string) (queue: 'a t) (prio: priority) (elt: 'a): unit =
    (* Printf.printf "-insert\n%!" ;
    Printf.printf "max depth: %d\n%!" (max_depth queue) ;
    dump _f queue ; *)
    match queue with
      | {content = Empty} ->
        (* Printf.printf "1st branch\n%!" ; *)
       queue.content <- Node(empty(), (prio, elt), empty()) ;
       (* Printf.printf "new val:\n%!" ; *)
       (* dump _f queue ; *)
      | {content = Node(left, (p, e), right)} ->
        (* Printf.printf "2nd branch (prio <= p: %b)\n%!" (prio <= p); *)
        if prio <= p
        then begin queue.content <- Node(right, (prio, elt), left) ; insert  _f right p e end
        else begin queue.content <- Node(right, (p, e), left) ; insert _f right prio elt end
        (* Printf.printf "new val:\n%!" ; *)
        (* dump _f queue *)

  let to_list_bad (queue: 'a t): 'a list =
    fold (fun acc (_, elt) -> elt :: acc) [] queue |> List.rev

  exception Queue_is_empty

  let rec remove_top (queue: 'a t): unit = match queue with
    | {content = Empty} -> raise Queue_is_empty
    | {content = Node(left, _, {content=Empty}) } -> queue.content <- left.content
    | {content = Node({content=Empty}, _, right) } -> queue.content <- right.content
    | {content = Node(({content = Node(_, (lprio, lelt), _)} as left), _, ({content = Node(_, (rprio, relt), _)} as right))} ->
      if lprio <= rprio
        then begin queue.content <- Node(left, (lprio, lelt), right) ; remove_top left
        end
        else begin
          queue.content <- Node(left, (rprio, relt), right) ; remove_top right
        end

  let extract queue: (priority * 'a) = match queue with
    | {content = Empty} -> raise Queue_is_empty
    | {content = Node(_, (prio, elt), _)} -> remove_top queue; (prio, elt)

  let rec mem (queue: 'a t) (elt: 'a) = match queue with
    | {content = Empty} -> false
    | {content = Node(left, (_, e), right)} ->
      if e = elt then true
      else mem left elt || mem right elt
  
  let rec find (queue: 'a t) (elt: 'a) = match queue with
    | {content = Empty} -> None
    | {content = Node(left, (prio, e), right)} ->
      if e = elt then Some (prio, e)
      else begin
        match find left elt with
        | Some x -> Some x
        | None -> find right elt
      end
    
    let rec find_where (queue: 'a t) (f: 'a -> bool) = match queue with
      | {content = Empty} -> None
      | {content = Node(left, (prio, e), right)} ->
        if f e then Some (prio, e)
        else begin
          match find_where left f with
          | Some x -> Some x
          | None -> find_where right f
        end

  let rec remove (queue: 'a t) (elt: 'a): unit =
    match queue with
      | {content = Empty} -> ()
      | {content = Node({content = Empty}, (_, e), {content = Empty})} when e = elt -> queue.content <- Empty
      | {content = Node(left, (_, e), {content = Empty})} when e = elt -> queue.content <- left.content
      | {content = Node({content = Empty}, (_, e), right)} when e = elt -> queue.content <- right.content
      | {content = Node(left, (prio, e), right)} ->
        if e = elt then remove_top queue
        else begin remove left elt ; remove right elt end
    (* let rec imp (queue: 'a t): unit = function
      | Empty -> Empty
      | Node(prio, e, left, right) ->
        if e = elt then remove_top queue
        else Node(prio, e, imp left, imp right)
    in imp queue *)

  let update_priority _f queue prio elt =
    Printf.printf "update_priority (%d, %s) (isin: %b)\n%!" prio (_f elt) (mem queue elt) ;
    if not (mem queue elt) then ()
    else begin
      Printf.printf "- size[initial]: %d\n%!" (size queue) ;
      let old_size = size queue in
      let was_in_queue = mem queue elt in
      remove queue elt ;
      Printf.printf "- size[after remove]: %d\n%!" (size queue) ;
      if was_in_queue then assert (not (mem queue elt)) ;
      if was_in_queue then assert (size queue = old_size - 1) ;
      insert _f queue prio elt ;
      Printf.printf "- size[after insert]: %d\n%!" (size queue) ;
      let new_size = size queue in
      assert (mem queue elt) ;
      Printf.printf "old_size: %d, new_size: %d\n%!" old_size new_size ;
      assert (new_size = old_size)
    end
end;;


module AStar = struct
  type 'a node = {
    data : 'a;
    mutable gscore : int;
    mutable fscore : int;
    mutable parent : 'a node option;
  }

  let _fmt_elem _ = "TODO" ;;

  let a_star_search start goal successors cost heuristic =
    let open_set = PriorityQueue2.empty () in
    let closed_set = Hashtbl.create 16 in

    let open_add node = PriorityQueue2.insert _fmt_elem open_set (node.fscore) node in
    let open_remove () = PriorityQueue2.extract open_set |> snd in
    let open_empty () = PriorityQueue2.is_empty open_set in

    let rec reconstruct_path node acc =
      match node.parent with
      | Some parent -> reconstruct_path parent (node.data :: acc)
      | None -> node.data :: acc
    in

    start.gscore <- 0;
    start.fscore <- heuristic start.data goal [];

    open_add start;

    let rec loop () =
      if open_empty () then None
      else
        let current = open_remove () in
        if current.data = goal then Some (reconstruct_path current [])
        else begin
          Hashtbl.add closed_set current.data ();
          let neighbors = successors current.data in
          neighbors |> List.iter (fun neighbor ->
            if not (Hashtbl.mem closed_set neighbor) then (
              let tentative_gscore = current.gscore + cost current.data neighbor in
              let neighbor_node =
                match PriorityQueue2.find_where open_set (fun node -> node.data = neighbor) with
                | Some (_, node) -> node
                | None -> { data = neighbor; gscore = max_int; fscore = max_int; parent = None }
              in
              if tentative_gscore < neighbor_node.gscore then (
                neighbor_node.gscore <- tentative_gscore;
                neighbor_node.fscore <- tentative_gscore + heuristic neighbor goal (reconstruct_path current []);
                neighbor_node.parent <- Some current;
                open_add neighbor_node
              )
          )) ;
          loop ()
        end
    in

    loop ()
end ;;


let path_to_dirs_string path =
  let seq = List.to_seq path in
  Seq.zip seq (Seq.drop 1 seq) |> Seq.map (fun ((x1,y1), (x2,y2)) ->
    match x2-x1, y2-y1 with
      | -1, 0 -> 'L'
      | +1, 0 -> 'R'
      | 0, -1 -> 'U'
      | 0, +1 -> 'D'
      | _ -> failwith "wtf"
  ) |> String.of_seq
;;


let string_of_pos (x,y) = Printf.sprintf "(%i,%i)" x y ;;

let pt01 regions =
  let imp (region, robot, shelter) =
    let h = Array.length region in
    let w = Array.length region.(0) in
    let heuristic_cost_estimate _ _ _ = 0 in
    let cost _ _ = 1 in
    let neighbors_from (x,y) =
      List.filter (fun (x,y) ->
        x >= 0 && y >= 0 && x < w && y < h && region.(y).(x) = Path
      ) [(x-1, y); (x, y-1); (x+1, y); (x, y+1)]
    in
    let start: (int*int) AStar.node = { data = robot; gscore = min_int; fscore = min_int; parent = None } in
    let goal = shelter in
    let path = AStar.a_star_search start goal neighbors_from cost heuristic_cost_estimate in
    match path with
      | None -> failwith "Goal not reachable"
      | Some path -> List.length path - 1
  in
  regions
    |> List.map (fun (region,robots,shelters) ->
      let barrier_indices = range_excl 0 (Array.length region.(0)) |> Seq.filter (fun x ->
        range_excl 0 (Array.length region) |> Seq.for_all (fun y -> region.(y).(x) = Crystal )
      ) in
      Seq.zip barrier_indices (Seq.drop 1 barrier_indices) |> Seq.fold_left (fun acc (x1,x2) ->
        let region = Array.init_matrix (Array.length region) (x2-x1+1) (fun y x -> region.(y).(x+x1) ) in
        let pick1 set =
          let set = CoordSet.filter (fun (x,_) -> x > x1 && x < x2) set in
          assert (CoordSet.cardinal set = 1) ;
          let x,y = CoordSet.choose set in
          (x-x1), y
        in
        let robot = pick1 robots in
        let shelter = pick1 shelters in
        (region, robot, shelter)::acc
      ) []
    )
    |> List.map (fun regions ->
      regions |> List.map imp |> List.fold_left ((+)) 0
    )
    |> List.fold_left (( * )) 1
;;


let () =
  Printexc.record_backtrace true ;
  let input = "input.txt" |> read_lines in
  input |> parse_input |> pt01 |> Printf.printf "pt01: %i\n%!" ;
  (* input |> parse_input |> pt02 |> Printf.printf "pt02: %i\n%!" ; *)
;;