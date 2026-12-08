let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;


let parse_input lines =
  let nth = List.nth lines in
  let seed = nth 0 |> String.take_last_while ((<>) ' ') in
  let start = nth 1 |> String.take_last_while ((<>) ' ') in
  let length = nth 2 |> String.take_last_while ((<>) ' ') in
  (seed, int_of_string start, int_of_string length)
;;



let pt01 (seed, start, length) =
  let rev_append s1 s2 =
    String.fold_right (fun c acc -> acc ^ String.of_char c) s2 s1
  in
  let rec step n pw =
    let pw = rev_append pw (String.sub pw (n-1) n) in
    if String.length pw >= start + length - 1 then
      String.sub pw (start-1) length
    else
      step (n+1) pw
  in
  step 1 seed
;;



let pt02 (seed, start, length) =
  (* could also reuse this for pt01, if we drop the start offset addition *)
  let start = start + 100_000_000_000_000 in (* 100 trillion (that's a lot) *)

  let rev_string s =
    s |> String.to_seq |> List.of_seq |> List.rev |> List.to_seq |> String.of_seq
  in

  let series = Seq.iterate ((+) 1) 1 |> Seq.scan (+) (String.length seed) in
  let exp_num_steps = series |> Seq.find_index (fun x -> x > start + length) |> Option.get in
  (* apparently not correct but close enough that if we make it a bit larger it does work *)
  let exp_num_steps = 3 * exp_num_steps in

  let rec imp' n left (right_rev: string Lazy.t) right_offset =
    (* if n mod 1_000_000 = 0 then (
      Printf.printf "imp3 n=%i #left=%i right_offset=%i\n%!" n (String.length left) right_offset ;
    ) ; *)
    if right_offset > start - 1 then
      let right_rev = Lazy.force right_rev in
      let text = rev_string right_rev ^ rev_string (String.sub left (n-1) n) in
      String.sub text (start - 1 - (right_offset - String.length right_rev)) length
    else
      (* lazy bc we only need to access this once, when we actually reached the end *)
      let next_right_rev = lazy (String.sub left (n-1) n) in
      let next_left = if String.length left >= exp_num_steps then
        left
      else
        (left ^ (rev_string (Lazy.force next_right_rev))) |> String.take_first exp_num_steps
      in
      imp' (n+1) next_left next_right_rev (right_offset+n)
  in
  imp' 1 seed (lazy "") (String.length seed)
;;


let () =
  Printexc.record_backtrace true ;
  let input = "input.txt" |> read_lines |> parse_input in
  input |> pt01 |> Printf.printf "pt01: %s\n%!" ;
  input |> pt02 |> Printf.printf "pt02: %s\n%!" ;
;;