let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;

type cond = Always | Less of int | Greater of int ;;
type op = Add of int | SubFrom of int ;;

let parse_input lines =
  lines |> List.map (fun line ->
    let tokens = line |> String.drop_first 6 |> String.split_on_char ' ' in
    let cond = match List.drop 3 tokens with
      | [] -> Always
      | "if"::"acc"::"<"::num::[] -> Less (int_of_string num)
      | "if"::"acc"::">"::num::[] -> Greater (int_of_string num)
      | _ -> failwith "uhhh"
    in
    let op = match tokens with
      | "acc"::"+"::num::_ -> Add (int_of_string num)
      | num::"-"::"acc"::_ -> SubFrom (int_of_string num)
      | _ -> failwith "hmmm"
    in
    cond, op
  )
;;


let pt01 initial insts =
  insts |> List.fold_left (fun acc (cond, op) ->
    let run = match cond with
      | Always -> true
      | Less n -> acc < n
      | Greater n -> acc > n
    in
    if run then
      match op with
        | Add n -> acc + n
        | SubFrom n -> n - acc
    else
      acc
  ) initial
;;


(* intersection of 2 exclusive ranges. (0,0) if they are disjoint *)
let inter r1 r2 =
  let l1,u1 = r1 in
  let l2,u2 = r2 in
  let l = Int.max l1 l2 in
  let u = Int.min u1 u2 in
  if l < u then (l,u) else (0,0)
;;


module RangeSet = struct
  module M = Map.Make (Int) ;;
  type t = int M.t

  let empty = M.empty ;;

  let add (l,u) s =
    if l >= u then s else
    (* merge w/ predecessor if it overlaps or touches [l, u) *)
    let l, u, s =
      match M.find_last_opt (fun k -> k <= l) s with
      | Some (l', u') when u' >= l -> (l', Int.max u' u, M.remove l' s)
      | _ -> (l, u, s)
    in
    (* absorb every following range that starts at or before u *)
    let rec absorb u s =
      match M.find_first_opt (fun k -> k >= l) s with
      | Some (l', u') when l' <= u -> absorb (Int.max u' u) (M.remove l' s)
      | _ -> (u, s)
    in
    let u, s = absorb u s in
    M.add l u s
  ;;

  let singleton (l,u) = add (l,u) empty ;;

  let fold f m acc =
    M.fold (fun l u acc -> f (l,u) acc) m acc
end ;;



let preimage insts (y: int) =
  let open RangeSet in

  (* walks one step back *)
  let rev1 (l,h) = function
    | Add n -> (l-n, h-n)
    | SubFrom n -> (n-(h-1), n-(l-1))
  in

  let matches (l,h) = function
    | Always -> (l,h)
    | Less n -> inter (l,h) (l,n)
    | Greater n -> inter (l,h) (n+1, h)
  in

  let matches_neg (l,h) = function
    | Always -> (l,h)
    | Less n -> inter (l,h) (n, h)
    | Greater n -> inter (l,h) (l, n+1)
  in

  let step (ys: RangeSet.t) (cond,op) =
    match cond with
      | Always ->
        fold (fun y ys -> add (rev1 y op) ys) ys empty
      | _ ->
        fold (fun y ys ->
          ys
            |> add (matches (rev1 y op) cond)
            |> add (matches_neg y cond)
        ) ys empty
  in

  let ys = List.fold_right (fun (cond, op) ys ->
    step ys (cond, op)
  ) insts (singleton (y,y+1)) in
  fold (fun (l,u) acc -> acc + (u-l)) ys 0
;;


let pt02 y insts =
  preimage insts y
;;


let () =
  Printexc.record_backtrace true ;
  let input = "input.txt" |> read_lines in
  input |> parse_input |> pt01 2026 |> Printf.printf "pt01: %i\n%!" ;
  input |> parse_input |> pt02 2026 |> Printf.printf "pt02: %i\n%!" ;
;;