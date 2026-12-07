let read_lines filename =
  let file = open_in filename in
  let rec imp acc = 
    try imp (input_line file :: acc)
    with End_of_file -> close_in file; List.rev acc
  in
  imp []
;;


type elt = Fixed of (int*int) | Offset of string * (int*int) | Between of (string * string) ;;

module StringHashtbl = Hashtbl.Make(String) ;;


let parse_input lines =
  let parse_coord (s: string) =
    let components = String.split_on_char ',' s in
    let x = List.nth components 0 in
    let y = List.nth components 1 in
    (int_of_string x), (int_of_string y)
  in
  let m = StringHashtbl.create (List.length lines) in
  lines |> List.iter (fun l ->
    let loc_name = l |> String.take_first_while ((<>) ' ') in
    (* if StringHashtbl.find_opt m loc_name <> None then (
      Printf.printf "Duplicate inst for %s\n%!" loc_name 
    ) ; *)
    let mapping: elt = if String.includes ~affix:"at" l then begin
      Fixed (l |> String.take_last_while ((<>) ' ') |> parse_coord) end
    else if String.includes ~affix:"from" l then
      let other_name = l |> String.take_last_while ((<>) ' ') in
      let offset = l
        |> String.drop_first_while ((<>) ' ')
        |> String.drop_first 4
        |> String.drop_last_while ((<>) ' ')
        |> String.drop_last 6
        |> parse_coord
      in
      Offset (other_name, offset)
    else if (String.includes ~affix:"between" l) then
      let nth = l |> String.split_on_char ' ' |> List.rev |> List.nth in
      Between (nth 2 , nth 0)
    else
      failwith "invalid input"
    in
    (* StringHashtbl.add m loc_name mapping *)
    match StringHashtbl.find_opt m loc_name with
      | None -> StringHashtbl.add m loc_name [mapping]
      | Some x -> StringHashtbl.replace m loc_name (mapping::x)
  ) ;
  m
;;



let rec solve m loc =
  let insts = StringHashtbl.find m loc in
  let inst = match insts with
    | [x] -> x
    | _ -> failwith "wtf"
  in
  match inst with
    | Fixed (x,y) -> (x,y)
    | Offset (loc, (x', y')) ->
      let (x,y) = solve m loc in 
      (x+x',y+y')
    | Between (l1, l2) ->
      let x1,y1 = solve m l1 in
      let x2,y2 = solve m l2 in
      ((x1+x2)/2), ((y1+y2)/2)
;;

let pt01 m =
  let x,y = solve m "SHOVEL" in
  Printf.printf "pt01: %i,%i\n%!" x y
;;



let () =
  Printexc.record_backtrace true ;
  let input = "input.txt" |> read_lines |> parse_input in
  pt01 input ;
  (* conns |> pt02 |> Printf.printf "pt02: %i\n%!" ; *)
;;