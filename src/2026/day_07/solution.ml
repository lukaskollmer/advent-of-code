let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;

type elt = Fixed of (int*int) | Offset of string * (int*int) | Between of string * string ;;


let parse_line line =
  let parse_coord (s: string) =
    let components = String.split_on_char ',' s in
    let x = List.nth components 0 in
    let y = List.nth components 1 in
    (int_of_string x), (int_of_string y)
  in
  let loc_name = line |> String.take_first_while ((<>) ' ') in
  let rhs = if String.includes ~affix:"at" line then begin
    Fixed (line |> String.take_last_while ((<>) ' ') |> parse_coord) end
  else if String.includes ~affix:"from" line then
    let other_name = line |> String.take_last_while ((<>) ' ') in
    let offset = line
      |> String.drop_first_while ((<>) ' ')
      |> String.drop_first 4
      |> String.drop_last_while ((<>) ' ')
      |> String.drop_last 6
      |> parse_coord
    in
    Offset (other_name, offset)
  else if String.includes ~affix:"between" line then
    let nth = line |> String.split_on_char ' ' |> List.rev |> List.nth in
    Between (nth 2 , nth 0)
  else
    failwith "invalid input"
  in
  loc_name, rhs
;;


let array_swap arr a b =
  let tmp = arr.(a) in
  arr.(a) <- arr.(b) ;
  arr.(b) <- tmp
;;


let range_incl l u =
  Seq.unfold (fun x -> if x > u then None else Some (x, x+1)) l
;;


(* implementation strongly based on https://en.wikipedia.org/wiki/Gaussian_elimination#Pseudocode,
   and some old java code i found in my old NumProg assignments,
   plus some additiona to make it more general-purpose for potential ftuure aoc tasks *)
let gauss (a: float array array) (b: (float*float) array): (float*float) option array =
  let m = Array.length b in
  let n = Array.length a.(0) in
  let pivot_col = Array.make m (-1) in
  let eps = 1e-12 in
  let h = ref 0 in
  let k = ref 0 in
  let swap_rows r1 r2 =
    array_swap a r1 r2 ;
    array_swap b r1 r2 ;
  in
  (* forward elimination (transform into row echelon form) *)
  while !h < m && !k < n do (
    (* Find the k-th pivot *)
    (* i_max := argmax (i = h ... m, abs(A[i, k])) *)
    (* index at which the expressio is the largest *)
    let i_max = range_incl !h (m-1)
      |> Seq.map (fun i -> (i, Float.abs (a.(i).(!k))))
      |> Seq.fold_left (fun acc (i,v) ->
        match acc with
          | None -> Some (i,v)
          | Some (i', v') -> if v > v' then Some (i,v) else acc
      ) None
      |> Option.get |> fst
    in
    (* if A[i_max, k] = 0: *)
    if Float.abs a.(i_max).(!k) < eps then
      (* No pivot in this column, pass to next column *)
      incr k
    else (
      swap_rows !h i_max ;
      (* Do for all rows below pivot: *)
      (* for i = h + 1 ... m: *)
      range_incl (!h+1) (m-1) |> Seq.iter (fun i ->
          let f = a.(i).(!k) /. a.(!h).(!k) in
          (* /* Fill with zeros the lower part of pivot column: */ *)
          a.(i).(!k) <- 0. ;
          (* /* Do for all remaining elements in current row: */ *)
          (* for j = k + 1 ... n: *)
          range_incl (!k+1) (n-1) |> Seq.iter (fun j ->
            (* A[i, j] := A[i, j] - A[h, j] * f *)
            a.(i).(j) <- a.(i).(j) -. a.(!h).(j) *. f ;
          ) ;
          (* same row operation on the right-hand side *)
          let (bx, by) = b.(i) and (hx, hy) = b.(!h) in
          b.(i) <- (bx -. hx *. f, by -. hy *. f)
      ) ;
      (* /* Increase pivot row and column */ *)
      pivot_col.(!h) <- !k ;
      incr h ;
      incr k ;
    )
  ) done ;
  (* back substitution *)
  let rank = !h in
  let x = Array.make n None in
  range_incl 0 (rank-1) |> List.of_seq |> List.rev |> List.iter (fun i ->
    let p = pivot_col.(i) in
    let piv = a.(i).(p) in
    (* remove x_p from the rows above *)
    range_incl 0 (i-1) |> Seq.iter (fun r -> 
      let f = a.(r).(p) /. piv in
      a.(r).(p) <- 0. ;
      range_incl (p+1) (n-1) |> Seq.iter (fun j ->
        a.(r).(j) <- a.(r).(j) -. a.(i).(j) *. f
      ) ;
      let (bx, by) = b.(r) and (hx, hy) = b.(i) in
      b.(r) <- (bx -. hx *. f, by -. hy *. f)
    ) ;
    (* x_p is unique if the rest of its row is zero (ie there are b=no free-variable terms) *)
    let unique = range_incl (p+1) (n-1) |> Seq.for_all (fun j -> Float.abs a.(i).(j) < eps) in
    if unique then (
      let (bx, by) = b.(i) in
      x.(p) <- Some (bx /. piv, by /. piv)
    )
  ) ;
  x
;;


let impl (input: string list) =
  let module StringSet = Set.Make(String) in
  let module StringHashtbl = Hashtbl.Make(String) in
  let input = List.map parse_line input in
  let locs = input |> List.fold_left (fun seen -> function
    | l, Fixed _ -> StringSet.add l seen
    | l, Offset (l', _) -> StringSet.(seen |> add l |> add l')
    | l, Between (l', l'') -> StringSet.(seen |> add l |> add l' |> add l'')
  ) StringSet.empty |> StringSet.to_list in
  let loc_idx loc = List.find_index ((=) loc) locs |> Option.get in
  let pos2f (x,y) = (float_of_int x), (float_of_int y) in
  let a = Array.make_matrix (List.length input) (List.length locs) 0. in
  let b = Array.make (List.length input) (0.,0.) in
  input |> List.iteri (fun i (loc, def) ->
    match def with
      | Fixed pos -> (
        b.(i) <- pos2f pos ;
        a.(i).(loc_idx loc) <- 1. ;
      )
      | Offset (loc', (x,y)) -> (
        b.(i) <- (float_of_int (-x),float_of_int (-y)) ;
        a.(i).(loc_idx loc) <- -1. ;
        a.(i).(loc_idx loc') <- 1. ;
      )
      | Between (loc', loc'') -> (
        b.(i) <- (0.,0.) ;
        a.(i).(loc_idx loc) <- -1. ;
        a.(i).(loc_idx loc') <- 0.5 ;
        a.(i).(loc_idx loc'') <- 0.5 ;
      )
  ) ;
  let res = gauss a b in
  let locs =
    let h = StringHashtbl.create (List.length locs) in
    res |> Array.iteri (fun i x ->
      let loc = List.nth locs i in
      StringHashtbl.add h loc x
    ) ;
    h
  in
  let get loc = 
    match StringHashtbl.find locs loc with
      | None -> "?"
      | Some (x,y) -> Printf.sprintf "%i,%i" (int_of_float x) (int_of_float y)
  in
  Printf.printf "pt01: %s\n%!" (get "SHOVEL") ;
  Printf.printf "pt02: %s\n%!" (get "X") ;
;;


let () =
  Printexc.record_backtrace true ;
  let input = "input.txt" |> read_lines in
  input |> impl ;
;;