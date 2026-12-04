let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;


type color = Any | Fixed of char ;;

let colors = ['r'; 'o'; 'y'; 'g'; 'b'; 'v'] ;;


let parse_insts line =
  String.fold_right (fun c acc ->
    (match c with '?' -> Any | _ -> Fixed c) :: acc
  ) line []
;;

let parse_input input =
  input |> List.map (fun line ->
    String.fold_right (fun c acc ->
      (match c with '?' -> Any | _ -> Fixed c) :: acc
    ) line []
  )
;;




(* determines of the instructions can produce the barcode *)
let produces barcode (insts: char list) =
  let len = String.length barcode in
  let result = insts |> List.to_seq |> Seq.cycle in
  Seq.equal (fun x y -> x = y || x = '?') (String.to_seq barcode) (Seq.take len result)
;;


let all_perms barcode =
  let rec imp (acc: char list list) idx =
    if idx >= String.length barcode then List.(acc |> map rev) else (
      match barcode.[idx] with
        | '?' -> imp (
          if acc = [] then (colors |> List.map (fun i -> [i])) else
          Seq.product (List.to_seq colors) (List.to_seq acc) |> Seq.map (fun (c, is) -> c :: is) |> List.of_seq
        ) (idx+1)
        (* for fixed chars, simply append (prepend) them to all inst lists we've seen so far *)
        | c -> imp (if acc = [] then [[c]] else List.(map (cons c) acc)) (idx+1)
    )
  in
  imp [] 0
;;

(* let pt01' barcode =
  let insts = parse_insts barcode in
  let check (s: char list Seq.t) =
    s
  in
  (* seq of all possible insts lengths *)
  Seq.init (String.length barcode) (fun x -> x+1)
    (* for each insts length, construct all possible insts seqs, ie all perms of substituting stuff into the wildcards *)
    |> Seq.flat_map (fun len -> (* returns a seq of all inst lists of length len *)
      insts
        |> List.take len
        |> List.fold_left (fun (acc: char list list) inst ->
          match inst with
            (* | Fixed _ -> Seq.append acc (Seq.singleton inst) *)
            Fixed -> 
            | Any -> 
        ) Seq.empty
    )
    |> check
;; *)


let pt01' barcode =
  Printf.printf "\n%s\n%!" barcode ;
  let perms = all_perms barcode in
  (* Printf.printf "#perms = %i\n%!" (List.length perms) ; *)
  (* perms |> List.iter (fun perm -> Printf.printf "- %s\n%!" (perm |> List.to_seq |> String.of_seq)) ; *)
  let matching = perms |> List.filter (produces barcode) in
  let shortest = matching |> List.sort (fun x y -> List.(Int.compare (length x) (length y))) |> List.hd in
  Printf.printf "%s -> %s\n%!" barcode (shortest |> List.to_seq |> String.of_seq) ;
  List.length shortest
;;


type action = SkipSubtree | Continue | StopAll ;;

let bfs barcode (f: char list -> action) =
  let queue = Queue.create () in
  (match barcode.[0] with
    | '?' -> Queue.add_seq queue (colors |> List.map (fun c -> [c]) |> List.to_seq)
    | c -> Queue.add [c] queue
  ) ;
  let rec process () =
    if Queue.is_empty queue then () else
    let insts = Queue.pop queue in
    match f insts with
      | Continue -> (
        let next_idx = List.length insts in
        (* we want to continue going down the subtree *)
        if next_idx < String.length barcode then match barcode.[List.length insts] with
        | '?' -> Queue.add_seq queue (colors |> List.map (fun c -> c::insts) |> List.to_seq)
        | c -> Queue.add (c::insts) queue else () ;
        process () (* TODO does this go somewhere else? *)
      )
      | SkipSubtree -> process () (* we simply dont add anything new to the queue *) ;
      | StopAll -> failwith "" (* TODO remove? *)
  in
  process ()
;;

let pt01' barcode =
  let best = ref None in
  bfs barcode (fun insts ->
    (* Printf.printf "%s\n%!" (insts |> List.to_seq |> String.of_seq) ; *)
    let insts = List.rev insts in
    if produces barcode insts then (
      match !best with
      | None -> best := Some insts
      | Some insts' -> if List.length insts < List.length insts' then best := Some insts
    ) ;
      Continue
  ) ;
  !best |> Option.get |> List.length
;;

let pt01 barcodes =
  barcodes |> List.fold_left (fun acc line -> acc + pt01' line) 0
;;



let () =
  Printexc.record_backtrace true ;
  let input = read_lines "input.txt" in
  (* let barcodes = parse_input input in *)
  input |> pt01 |> Printf.printf "Pt01: %i\n%!" ;
  (* map |> imp all_squares rotations |> Printf.printf "Pt02: %i\n%!" ; *)
;;
