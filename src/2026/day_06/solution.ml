let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;


let parse_input input =
  input |> List.map (fun line ->
    let src, dsts = String.split_first ~sep:"-" line |> Option.get in
    let src = int_of_string src in
    (* let dsts = line |> String.drop_first 2 |> String.split_on_char ',' |> List.map (fun s -> match int_of_string_opt s with Some i -> i | None -> failwith (Printf.sprintf "%s" s)) in *)
    let dsts = dsts |> String.split_on_char ',' |> List.map int_of_string in
    (src, dsts)
  )
;;


module IntSet = Set.Make(Int) ;;
module IntHashtbl = Hashtbl.Make(Int) ;;


let conns input =
  let conns = IntHashtbl.create (List.length input) in
  let _ =
    let add_connection l rs =
      match IntHashtbl.find_opt conns l with
      | None -> IntHashtbl.add conns l (IntSet.of_list rs)
      | Some rs' -> IntHashtbl.replace conns l (IntSet.add_seq (List.to_seq rs) rs')
    in
    input |> List.iter (fun (l,rs) ->
      add_connection l rs ;
      rs |> List.iter (fun r -> add_connection r [l])
  ) in
  conns
;;


(* recursively removes the outer nodes until only the center one is left *)
let pt01_peel g =
  let g = IntHashtbl.copy g in
  let rec imp () =
    let outer_nodes = g |> IntHashtbl.to_seq_keys |> Seq.filter (fun id -> IntHashtbl.find g id |> IntSet.cardinal < 4) |> IntSet.of_seq in
    (* remove outgoing paths for these nodes *)
    outer_nodes |> IntSet.iter (IntHashtbl.remove g) ;
    (* also remove their incoming paths *)
    g |> IntHashtbl.to_seq_keys |> List.of_seq |> List.iter (fun k ->
      let dsts = IntHashtbl.find g k in
      IntHashtbl.replace g k (IntSet.diff dsts outer_nodes)
    ) ;
    if IntHashtbl.length g = 1 then
      g |> IntHashtbl.to_seq |> List.of_seq |> List.hd |> fst
    else
      imp ()
  in
  imp ()
;;


(* uses bfs to find center node from corners *)
let pt01_bfs (g: IntSet.t IntHashtbl.t): int =
  let corners = IntHashtbl.fold (fun l rs acc -> if IntSet.cardinal rs = 2 then l::acc else acc) g [] in
  (* runs bfs to map each node to its distance from the nearest `ls` (ie the corners) *)
  let bfs ls =
    let queue = Queue.create () in
    let dist = IntHashtbl.create (IntHashtbl.length g) in
    let visit d l =
      if not (IntHashtbl.mem dist l) then (
        IntHashtbl.add dist l d;
        Queue.add l queue
      )
    in
    (* build up initial queue *)
    ls |> List.iter (fun l -> visit 0 l) ;
    let rec imp () = (* run *)
      if not (Queue.is_empty queue) then (
        let l = Queue.pop queue in
        IntHashtbl.find g l |> IntSet.iter (fun l' -> visit (IntHashtbl.find dist l + 1) l') ;
        imp ()
      ) ;
    in imp () ;
    dist
  in
  (* run multi-source-bfs from all 4 corners. last-reached node should be center (bc it's furthest away) *)
  let dist = bfs corners in
  IntHashtbl.fold (fun i d (b, bd) -> (* b: best node seen so far; bd: b's distance *)
    if d > bd then (i, d) else (b, bd)
  ) dist (-1, -1) |> fst
;; 


(* let pt01 = pt01_peel ;; *)
let pt01 = pt01_bfs ;;


let () =
  Printexc.record_backtrace true ;
  let conns = "input.txt" |> read_lines |> parse_input |> conns in
  conns |> pt01 |> Printf.printf "pt01: %i\n%!" ;
;;