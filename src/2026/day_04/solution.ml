let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;


(* determines if an instructions list could prodice a barcode, if all wildcard slots were allowed to match into arbitrary colors *)
let produces_ignoring_wildcards barcode insts =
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
  *)
  if not (produces_ignoring_wildcards barcode unresolved_insts) then false
  else
    unresolved_insts |> String.to_seqi
      (* obtain indices of all wildcard slots in the insts seq *)
      |> Seq.filter_map (fun (i, c) -> if c = '?' then Some i else None)
      (* map each wildcard slot to its set of possible colors *)
      |> Seq.map (fun i ->
        Seq.iterate ((+) n) i
          (* for all valid indices info the barcode, of occurrences of this slot, collect the colors appearing at these positions in the barcode *)
          |> Seq.drop 1
          |> Seq.take_while (fun i -> i < bc_len)
          |> Seq.fold_left (fun acc i -> match barcode.[i] with '?' -> acc | c -> CharSet.add c acc) CharSet.empty
      )
      (* determine if we observed at most a single color in the barcode, for occurrences of this wildcard slot *)
      |> Seq.for_all (fun s -> CharSet.cardinal s <= 1)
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
