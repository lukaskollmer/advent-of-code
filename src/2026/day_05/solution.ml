let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;


type button = Append of int | Multiply of int | Divide of int | Replace of int * int | Octal | Backspace ;;


let parse_buttons input =
  input |> String.split_on_char ' ' |> List.map (fun button ->
    let button = button |> String.drop_first 1 |> String.drop_last 1 in
    if String.starts_with ~prefix:"*" button then
      Multiply (button |> String.drop_first 1 |> int_of_string)
    else if String.starts_with ~prefix:"/" button then
      Divide  (button |> String.drop_first 1 |> int_of_string)
    else if String.includes ~affix:"->" button then
      Replace (button |> String.take_first 1 |> int_of_string, button |> String.take_last 1 |> int_of_string)
    else if button = "oct" then
      Octal
    else if button = "bksp" then
      Backspace
    else
      match int_of_string_opt button with
        | Some n -> Append n
        | None -> failwith "Invalid input"
  )
;;


let eval insts =
  (* let rec imp acc = function
    | Append d :: insts -> imp (acc * 10 + d) insts
    | Multiply n :: insts
  in *)
  (* imp 0 insts *)
  insts |> List.fold_left (fun acc -> function
    | Append d -> acc * 10 + d
    | Multiply n -> acc * n
    | Divide n -> acc / n
    | Replace (x,y) -> if acc = 0 then y else acc |> string_of_int |> String.replace_all ~sub:(string_of_int x) ~by:(string_of_int y) |> int_of_string
    | Octal -> acc |> Printf.sprintf "%o" |> int_of_string (* ??? *)
    | Backspace -> acc / 10
  ) 0
;;


let rec perms n l =
  if n = 0 then [[]]
  else
    let rest = perms (n-1) l in
    List.(concat_map (fun x -> map (fun p -> x::p) rest) l)
;;



let inst_to_string = function
  | Append d -> Printf.sprintf "[%i]" d
  | Multiply d -> Printf.sprintf "[*%i]" d
  | Divide d -> Printf.sprintf "[/%i]" d
  | Replace (x,y) -> Printf.sprintf "[%i->%i]" x y
  | Octal -> "[oct]"
  | Backspace -> "[bksp]"
;;

let insts_to_string insts =
  insts |> List.map inst_to_string |> String.concat " "
;;


let pt01 buttons =
  let module IntSet = Set.Make(Int) in
  let reachable = Seq.init 4 (fun x -> x)
    |> Seq.flat_map (fun n -> perms n buttons |> List.to_seq)
    |> Seq.fold_left (fun seen insts ->
      let res = eval insts in
      if IntSet.mem res seen then seen else (
        (* Printf.printf "%i: %s\n" res (insts_to_string insts) ; *)
        IntSet.add (eval insts) seen
      ) ;
    ) IntSet.empty
  in
  IntSet.fold (+) reachable 0
;;


let pt02 = pt01 ;;


let () =
  let input = "[9] [*9] [/2] [1->9] [oct] [bksp]" in
  let input = "[0->9] [5] [1->9] [oct] [*7] [bksp] [7] [*9] [/3]" in
  let buttons = parse_buttons input in
  buttons |> pt01 |> Printf.printf "Pt01: %i\n%!" ;
  (* input |> pt02 |> Printf.printf "Pt02: %i\n%!" ; *)
;;
