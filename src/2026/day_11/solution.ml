let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;

type cond = Always | Less of int | Greater of int ;;
type op = Add of int | Neg ;;

let parse_input lines =
  lines
    |> List.map (fun line ->
      let tokens = line |> String.drop_first 6 |> String.split_on_char ' ' in
      let cond = match List.drop 3 tokens with
        | [] -> Always
        | "if"::"acc"::"<"::num::[] -> Less (int_of_string num)
        | "if"::"acc"::">"::num::[] -> Greater (int_of_string num)
        | _ -> failwith "uhhh"
      in
      let ops = match tokens with
        | "acc"::"+"::num::_ -> [Add (int_of_string num)]
        | num::"-"::"acc"::_ -> [Neg; Add (int_of_string num)]
        | _ -> failwith "hmmm"
      in
      cond, ops
    )
;;


let pt01 insts =
  insts |> List.fold_left (fun acc (cond, ops) ->
    let run = match cond with
      | Always -> true
      | Less n -> acc < n
      | Greater n -> acc > n
    in
    if run then
      ops |> List.fold_left (fun acc -> function
        | Add n -> acc + n
        | Neg -> -acc
      ) acc
    else
      acc
  ) 2026
;;


let () =
  Printexc.record_backtrace true ;
  let input = "input.txt" |> read_lines in
  input |> parse_input |> pt01 |> Printf.printf "pt01: %i\n%!" ;
  (* input |> parse_input |> pt02 |> Printf.printf "pt02: %i\n%!" ; *)
;;