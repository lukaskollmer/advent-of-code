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


let eval1 acc = function
  | Append d -> acc * 10 + d
  | Multiply n -> acc * n
  | Divide n -> acc / n
  | Subst (a,b) ->
    if acc = 0 then
      b
    else
      acc |> string_of_int |> String.replace_all ~sub:(string_of_int a) ~by:(string_of_int b) |> int_of_string
  | Octal -> acc |> Printf.sprintf "%o" |> int_of_string (* ??? *)
  | Delete -> acc / 10
;;

let eval1 acc inst =
  let res = eval1 acc inst in
  if res > 9999 then acc else res
;;

let eval insts = insts |> List.fold_left eval1 0 ;;


let rec perms n l =
  if n = 0 then [[]]
  else
    let rest = perms (n-1) l in
    List.(concat_map (fun x -> map (fun p -> x::p) rest) l)
;;


let pt01 buttons =
  let module IntSet = Set.Make(Int) in
  let reachable = Seq.init 4 (fun x -> x)
    |> Seq.flat_map (fun n -> perms n buttons |> List.to_seq)
    |> Seq.fold_left (fun seen insts ->
      IntSet.add (eval insts) seen
    ) IntSet.empty
  in
  IntSet.fold (+) reachable 0
;;


let pt02 buttons =
  let module IntSet = Set.Make(Int) in
  let seen = ref IntSet.empty in
  let rec imp acc =
    buttons |> List.iter (fun b ->
      let acc = eval1 acc b in
      match IntSet.mem acc !seen with
        | true -> () (* we've already been here. no need to continue. *)
        | false -> (
          seen := IntSet.add acc !seen ;
          imp acc
        )
    )
  in
  imp 0 ;
  IntSet.fold (+) !seen 0
;;


let () =
  let input = "[0->9] [5] [1->9] [oct] [*7] [bksp] [7] [*9] [/3]" in
  let buttons = parse_buttons input in
  buttons |> pt01 |> Printf.printf "Pt01: %i\n%!" ;
  buttons |> pt02 |> Printf.printf "Pt02: %i\n%!" ;
;;
