open Base
open Stdio
open Angstrom

type interval =
  { starti : string
  ; endi : string
  }

(*
  Read file
*)
let file = "day2.txt"
let data = In_channel.read_all file

(*
  Parsing using Angstrom
*)
let is_digit c = Char.is_digit c
let parse_int = take_while1 is_digit

let parse_interval =
  let* s = parse_int in
  let* _ = char '-' in
  let* e = parse_int in
  return { starti = s; endi = e }
;;

let parse_interval_list =
  let* intervals = sep_by1 (char ',') parse_interval in
  let* _ = end_of_line <|> end_of_input in
  return intervals
;;

let parse_data data =
  match parse_string ~consume:All parse_interval_list data with
  | Ok intervals -> intervals
  | Error msg -> failwith msg
;;

let intervals = parse_data data

let fix_interval { starti = s; endi = e } =
  let ls = String.length s in
  let le = String.length e in
  let s' = if ls % 2 = 0 then s else "1" ^ String.make ls '0' in
  let e' = if le % 2 = 0 then e else String.make (le - 1) '9' in
  { starti = s'; endi = e' }
;;

let fixed_intervals =
  intervals
  |> List.map ~f:fix_interval
  |> List.filter ~f:(fun { starti = s; endi = e } -> Int.of_string s < Int.of_string e)
;;

let invalid_ids { starti; endi } =
  let ls = String.length starti in
  let le = String.length endi in
  let start' = String.drop_suffix starti (ls / 2) |> Int.of_string in
  let end' = String.drop_suffix endi (le / 2) |> Int.of_string in
  if ls % 2 = 1 || le % 2 = 1
  then failwith "Invalid interval"
  else (
    let rec aux acc from =
      if from > end'
      then acc
      else (
        let from_str = Int.to_string from in
        let id_to_check = from_str ^ from_str in
        if
          Int.of_string id_to_check < Int.of_string starti
          || Int.of_string id_to_check > Int.of_string endi
        then aux acc (from + 1)
        else aux (Int.of_string id_to_check :: acc) (from + 1))
    in
    aux [] start')
;;

let result =
  fixed_intervals
  |> List.map ~f:invalid_ids
  |> List.fold_left ~init:0 ~f:(fun acc l -> l |> List.fold_left ~init:acc ~f:( + ))
;;

let () = printf "part 1: %d\n" result

let has_duplicate len str =
  let prefix = String.prefix str len in
  if String.length str < 2
  then false
  else (
    let rec aux acc str' =
      if String.length str' = 0
      then acc
      else if String.length str' < len
      then false
      else (
        match acc with
        | true ->
          if String.equal (String.prefix str' len) prefix
          then aux true (String.drop_prefix str' len)
          else false
        | false -> false)
    in
    aux true str)
;;

let invalid_ids_of_len len { starti; endi } =
  let starti = Int.of_string starti in
  let endi = Int.of_string endi in
  let rec aux acc from =
    if from > endi
    then acc
    else (
      match has_duplicate len (Int.to_string from) with
      | true -> aux (from :: acc) (from + 1)
      | false -> aux acc (from + 1))
  in
  aux [] starti
;;

let invalid_ids interval =
  let maxlen = String.length interval.endi / 2 in
  let rec loop acc len =
    if len > maxlen
    then acc
    else (
      let l =
        invalid_ids_of_len len interval |> Set.of_list (module Int) |> Set.union acc
      in
      loop l (len + 1))
  in
  loop (Set.empty (module Int)) 1
;;

let result =
  intervals
  |> List.fold_left ~init:0 ~f:(fun acc interval ->
    Set.fold (invalid_ids interval) ~init:acc ~f:( + ))
;;

let () = printf "Part2: %d\n" result
