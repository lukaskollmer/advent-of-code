let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;


type button = Append of int | Multiply of int | Divide of int | Subst of int * int | Octal | Delete ;;


let parse_buttons input =
  input |> String.split_on_char ' ' |> List.map (fun button ->
    let button = button |> String.drop_first 1 |> String.drop_last 1 in
    if String.starts_with ~prefix:"*" button then
      Multiply (button |> String.drop_first 1 |> int_of_string)
    else if String.starts_with ~prefix:"/" button then
      Divide  (button |> String.drop_first 1 |> int_of_string)
    else if String.includes ~affix:"->" button then
      Subst (button |> String.take_first 1 |> int_of_string, button |> String.take_last 1 |> int_of_string)
    else if button = "oct" then
      Octal
    else if button = "bksp" then
      Delete
    else
      match int_of_string_opt button with
        | Some n -> Append n
        | None -> failwith "Invalid input"
  )
;;


let replace_digits a b i =
  (* walk input from right to left and build up new number w/ replacements in acc *)
  let rec imp acc p = function
    | 0 ->
      (* we're at the end (ie have consumed all difits) *)
      acc
    | i ->
      let q = i / 10 in (* remaining input w/ last digit dropped *)
      let acc = if i - q * 10 = a then acc + p else acc in
      imp acc (p * 10) q
  in
  if i = 0 then (if a = 0 then b else 0)
  else
    let d = (b - a) * imp 0 1 (abs i) in
    if i < 0 then i - d else i + d
;;


let eval1 acc = function
  | Append d -> acc * 10 + d
  | Multiply n -> acc * n
  | Divide n -> acc / n
  | Subst (a,b) ->
    if acc = 0 then b else replace_digits a b acc
  | Octal -> acc |> Printf.sprintf "%o" |> int_of_string (* ??? *)
  | Delete -> acc / 10
;;

let eval1 acc inst =
  let res = eval1 acc inst in
  if res > 9999 then acc else res
;;

let eval insts = insts |> List.fold_left eval1 0 ;;


(* pick n from l, with repeated selections allowed *)
let rec perms l n =
  if n = 0 then Seq.singleton []
  else
    let rest = perms l (n-1) in
    Seq.(concat_map (fun x -> map (fun p -> x::p) rest) l)
;;


let pt01 buttons =
  let module IntSet = Set.Make(Int) in
  let perms = perms (List.to_seq buttons) in
  let reachable = Seq.init 4 (fun x -> x)
    |> Seq.flat_map perms
    |> Seq.fold_left (fun seen insts ->
      IntSet.add (eval insts) seen
    ) IntSet.empty
  in
  IntSet.fold (+) reachable 0
;;


let pt02 buttons =
  let module IntSet = Set.Make(Int) in
  let rec imp acc seen =
    buttons |> List.fold_left (fun seen b ->
      let acc = eval1 acc b in
      if not (IntSet.mem acc seen) then
        (* we haven't been here yet and need to descend. *)
        imp acc (IntSet.add acc seen)
      else
        (* we've already been here. no need to continue. *)
        seen
    ) seen
  in
  let seen = imp 0 IntSet.empty in
  IntSet.fold (+) seen 0
;;


let () =
  let input = "[0->9] [5] [1->9] [oct] [*7] [bksp] [7] [*9] [/3]" in
  let buttons = parse_buttons input in
  buttons |> pt01 |> Printf.printf "Pt01: %i\n%!" ;
  buttons |> pt02 |> Printf.printf "Pt02: %i\n%!" ;
;;
