open Base
open Stdio

let file = "day1.txt"
let data = In_channel.read_lines file

let parse_data data =
  List.map data ~f:(fun str ->
    let c = String.drop_prefix str 1 in
    match String.prefix str 1 with
    | "L" -> -Int.of_string c
    | "R" -> Int.of_string c
    | _ -> failwith "Invalid movement")
;;

let result =
  let start = 50, 0 in
  List.fold (parse_data data) ~init:start ~f:(fun (pos, count) m ->
    let p = (pos + m) % 100 in
    p, if Int.equal p 0 then count + 1 else count)
in
printf "Part 1: %d\n" (snd result)
;;

let result =
  let start = 50, 0 in
  List.fold (parse_data data) ~init:start ~f:(fun (pos, count) m ->
    let round = Int.abs (m / 100) in
    let remainder = Int.rem m 100 in
    let end_pos = pos + remainder in
    let end_pos_mod = end_pos % 100 in
    let r =
      if end_pos_mod = 0
      then end_pos_mod, count + round + 1
      else if (end_pos < 0 || end_pos > 100) && not (pos = 0)
      then end_pos_mod, count + 1 + round
      else end_pos_mod, count + round
    in
    r)
in
printf "Part 2: %d\n" (snd result)
