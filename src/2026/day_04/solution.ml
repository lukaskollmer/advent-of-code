let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;


let produces_ignoring_inst_wildcards barcode insts =
  let len = String.length barcode in
  let barcode = String.to_seq barcode in
  let insts = insts |> String.to_seq |> Seq.cycle |> Seq.take len in
  Seq.equal (fun x y -> x = y || x = '?' || y = '?') barcode insts
;;


let imp_fixed_len barcode n: bool =
  let module CharSet = Set.Make(Char) in
  let bc_len = String.length barcode in
  let unresolved_insts = String.take_first n barcode in
  (*
  project the unresolved insts onto the barcode and check where they'd overlap with ? chars, after the 1st occurrence.
  then, for each ? in the insts, build up a set S of all non-? chars that matched onto the ?
  -> if |S| = 0: we can substitute any color into the slot
  -> if |S| = 1: that's the color
  -> if |S| > 1: not a match
  TODO maybe also have early termination instead of building up all sets and only then checking at the end?
  *)
  if not (produces_ignoring_inst_wildcards barcode unresolved_insts) then false
  else
    let wildcard_slot_indices = unresolved_insts |> String.to_seqi |> Seq.filter_map (fun (i, c) -> if c = '?' then Some i else None) in
    let wildcard_slot_candidates = wildcard_slot_indices |> Seq.map (fun i ->
      Seq.iterate (fun x -> x + n + 0) i
        |> Seq.take_while (fun i -> i < bc_len)
        |> Seq.fold_left (fun acc i -> match barcode.[i] with '?' -> acc | c -> CharSet.add c acc) CharSet.empty
    ) in
    wildcard_slot_candidates |> Seq.for_all (fun s ->
      match CharSet.cardinal s with
        | 0 -> true
        | 1 -> true
        | _ -> false
    )
;;


let imp (barcode: string): int =
  Seq.init (String.length barcode) (fun x -> x + 1)
    |> Seq.fold_left (fun state len -> match state with Some _ -> state | None ->
      (* see if we can find a list of instructions of length `len` that produces `barcode` *)
      if imp_fixed_len barcode len then Some len else None
    ) None
    |> Option.get
;;


let pt01 barcodes =
  barcodes |> List.fold_left (fun acc line -> acc + imp line) 0
;;

let pt02 barcodes =
  String.concat "" barcodes |> imp
;;


let () =
  let input = read_lines "input.txt" in
  input |> pt01 |> Printf.printf "Pt01: %i\n%!" ;
  input |> pt02 |> Printf.printf "Pt02: %i\n%!" ;
;;
