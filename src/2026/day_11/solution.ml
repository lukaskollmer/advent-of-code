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
  lines
    |> List.map (fun line ->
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


module Range = struct
  type t = int * int

  let compare (a: t) (b: t) =
    let (x1,y1) = a in
    let (x2,y2) = b in
    match Int.compare x1 x2 with
      | 0 -> Int.compare y1 y2
      | x -> x
  ;;

  let add (l,u) n = (l+n, u+n)

  let sub (l,u) n = (l-n, u-n)
  let sub' n (l,u) = (n-l, n-u)

  let contains (l,u) x = x >= l && x < u

  let is_empty (l,u) = u <= l

  let inter r1 r2 =
    let l1,u1 = r1 in
    let l2,u2 = r2 in
    let l = Int.max l1 l2 in
    let u = Int.min u1 u2 in
    if l < u then (l,u) else (0,0)
end ;;



module RangeSet2 = struct
  module M = Map.Make (Int) ;;
  module IntSet = Set.Make(Int) ;;

  type t = int M.t

  let empty = M.empty ;;

  let add lo hi s =
    (* Printf.printf "add %i..<%i\n%!" lo hi ; *)
    if lo >= hi then s else
    (* merge w/ predecessor if it overlaps or touches [lo, hi) *)
    let lo, hi, s =
      match M.find_last_opt (fun k -> k <= lo) s with
      | Some (l, h) when h >= lo -> (l, max h hi, M.remove l s)
      | _ -> (lo, hi, s)
    in
    (* absorb every following range that starts at or before hi *)
    let rec absorb hi s =
      match M.find_first_opt (fun k -> k >= lo) s with
      | Some (l, h) when l <= hi -> absorb (max h hi) (M.remove l s)
      | _ -> (hi, s)
    in
    let hi, s = absorb hi s in
    M.add lo hi s
  ;;

  let add' (l,h) s = add l h s

  let singleton (l,h) = add l h empty

  let fold = M.fold ;;
end ;;



let preimage insts (y: int) =
  (* walks one step back *)
  let rev1 (l,h) = function
    | Add n -> (l-n, h-n)
    | SubFrom n -> (n-(h-1), n-(l-1))
  in

  let matches (l,h) = function
    | Always -> (l,h)
    | Less n -> Range.inter (l,h) (l,n)
    | Greater n -> Range.inter (l,h) (n+1, h)
  in

  let matches_neg (l,h) = function
    | Always -> (l,h)
    | Less n -> Range.inter (l,h) (n, h)
    | Greater n -> Range.inter (l,h) (l, n+1)
  in

  let step (ys: RangeSet2.t) (cond,op) =
    match cond with
      | Always -> (
        RangeSet2.fold (fun l h ys ->
          RangeSet2.add' (rev1 (l,h) op) ys
        ) ys RangeSet2.empty
      )
      | _ -> (
        RangeSet2.fold (fun l h ys ->
          let y = (l,h) in
          let y' = rev1 y op in
          let ys = RangeSet2.add' (matches y' cond) ys in
          let ys = RangeSet2.add' (matches_neg y cond) ys in
          ys
        ) ys RangeSet2.empty
      )
  in

  let ys = insts |> List.rev |> List.fold_left (fun ys (cond, op) ->
    step ys (cond, op)
  ) (RangeSet2.singleton (y,y+1)) in
  RangeSet2.fold (fun l h acc -> acc + (h-l)) ys 0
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