open Base
open Stdio

let file = "day4.txt"
let data = In_channel.read_lines file

type cell =
  | Empty
  | Roll

let height, width =
  let height = List.length data in
  match data with
  | hd :: _ -> height, String.length hd
  | [] -> failwith "Invalid input"
;;

let map = Array.make_matrix ~dimx:width ~dimy:height Empty

let parse data =
  List.iteri data ~f:(fun y line ->
    String.iteri line ~f:(fun x c ->
      match c with
      | '@' -> map.(x).(y) <- Roll
      | '.' -> map.(x).(y) <- Empty
      | _ ->
        printf "%c\n" c;
        failwith "Invlid input"))
;;

let () = parse data

let adjacent_roll_count x y map =
  let height = Array.length map in
  let width = Array.length map.(0) in
  match map.(x).(y) with
  | Empty -> 0
  | Roll ->
    let directions = [ 1, 0; 1, -1; 0, -1; -1, -1; -1, 0; -1, 1; 0, 1; 1, 1 ] in
    List.fold_left directions ~init:0 ~f:(fun acc (dx, dy) ->
      if x + dx >= 0 && x + dx < width && y + dy >= 0 && y + dy < height
      then (
        match map.(x + dx).(y + dy) with
        | Empty -> acc
        | Roll -> acc + 1)
      else acc)
;;

let () =
  let result =
    Array.foldi map ~init:0 ~f:(fun x acc line ->
      Array.foldi line ~init:acc ~f:(fun y acc' cell ->
        match cell with
        | Empty -> acc'
        | Roll ->
          let count = adjacent_roll_count x y map in
          if count < 4 then acc' + 1 else acc'))
  in
  printf "Part 1: %d\n" result
;;

let () =
  let rec loop count map =
    let height = Array.length map in
    let width = Array.length map.(0) in
    let map' = Array.make_matrix ~dimx:width ~dimy:height Empty in
    let count' =
      Array.foldi map ~init:0 ~f:(fun x acc line ->
        Array.foldi line ~init:acc ~f:(fun y acc' cell ->
          match cell with
          | Empty -> acc'
          | Roll ->
            let count = adjacent_roll_count x y map in
            if count < 4
            then acc' + 1
            else (
              map'.(x).(y) <- Roll;
              acc')))
    in
    if count' = 0 then count else loop (count + count') map'
  in
  let result = loop 0 map in
  printf "Part 2: %d\n" result
;;
