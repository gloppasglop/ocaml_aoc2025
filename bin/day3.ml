open Base
open Stdio

let file = "day3.txt"
let data = In_channel.read_lines file

let parse data =
  data
  |> List.map ~f:(fun str ->
    List.map (String.to_list str) ~f:(fun c -> c |> String.of_char |> Int.of_string))
;;

let max2 l =
  let rec aux (first, second) = function
    | [] -> first, second
    | x :: y :: tail ->
      let next = y :: tail in
      if x > first
      then aux (x, y) next
      else if y >= second
      then aux (first, y) next
      else aux (first, second) next
    | _ :: [] -> first, second
  in
  aux (-1, -1) l
;;

let () =
  let result =
    List.fold_left (parse data) ~init:0 ~f:(fun acc l ->
      let first, second = max2 l in
      acc + (first * 10) + second)
  in
  printf "Part 1: %d\n" result
;;

(* Ugly version *)
let max12 l =
  let rec aux
            ( first
            , second
            , third
            , fourth
            , fifth
            , sixth
            , seventh
            , eighth
            , ninth
            , tenth
            , eleventh
            , twelveth )
    = function
    | [] ->
      ( first
      , second
      , third
      , fourth
      , fifth
      , sixth
      , seventh
      , eighth
      , ninth
      , tenth
      , eleventh
      , twelveth )
    | x1 :: x2 :: x3 :: x4 :: x5 :: x6 :: x7 :: x8 :: x9 :: x10 :: x11 :: x12 :: tail ->
      let next =
        x2 :: x3 :: x4 :: x5 :: x6 :: x7 :: x8 :: x9 :: x10 :: x11 :: x12 :: tail
      in
      if x1 > first
      then aux (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12) next
      else if x2 > second
      then aux (first, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12) next
      else if x3 > third
      then aux (first, second, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12) next
      else if x4 > fourth
      then aux (first, second, third, x4, x5, x6, x7, x8, x9, x10, x11, x12) next
      else if x5 > fifth
      then aux (first, second, third, fourth, x5, x6, x7, x8, x9, x10, x11, x12) next
      else if x6 > sixth
      then aux (first, second, third, fourth, fifth, x6, x7, x8, x9, x10, x11, x12) next
      else if x7 > seventh
      then
        aux (first, second, third, fourth, fifth, sixth, x7, x8, x9, x10, x11, x12) next
      else if x8 > eighth
      then
        aux
          (first, second, third, fourth, fifth, sixth, seventh, x8, x9, x10, x11, x12)
          next
      else if x9 > ninth
      then
        aux
          (first, second, third, fourth, fifth, sixth, seventh, eighth, x9, x10, x11, x12)
          next
      else if x10 > tenth
      then
        aux
          ( first
          , second
          , third
          , fourth
          , fifth
          , sixth
          , seventh
          , eighth
          , ninth
          , x10
          , x11
          , x12 )
          next
      else if x11 > eleventh
      then
        aux
          ( first
          , second
          , third
          , fourth
          , fifth
          , sixth
          , seventh
          , eighth
          , ninth
          , tenth
          , x11
          , x12 )
          next
      else if x12 > twelveth
      then
        aux
          ( first
          , second
          , third
          , fourth
          , fifth
          , sixth
          , seventh
          , eighth
          , ninth
          , tenth
          , eleventh
          , x12 )
          next
      else
        aux
          ( first
          , second
          , third
          , fourth
          , fifth
          , sixth
          , seventh
          , eighth
          , ninth
          , tenth
          , eleventh
          , twelveth )
          next
    | _ ->
      ( first
      , second
      , third
      , fourth
      , fifth
      , sixth
      , seventh
      , eighth
      , ninth
      , tenth
      , eleventh
      , twelveth )
  in
  aux (-1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1) l
;;

let () =
  let result =
    List.fold_left (parse data) ~init:0 ~f:(fun acc l ->
      let ( first
          , second
          , third
          , fourth
          , fifth
          , sixth
          , seventh
          , eighth
          , ninth
          , tenth
          , eleventh
          , twelveth )
        =
        max12 l
      in
      acc
      + (first * (10 ** 11))
      + (second * (10 ** 10))
      + (third * (10 ** 9))
      + (fourth * (10 ** 8))
      + (fifth * (10 ** 7))
      + (sixth * (10 ** 6))
      + (seventh * (10 ** 5))
      + (eighth * (10 ** 4))
      + (ninth * (10 ** 3))
      + (tenth * (10 ** 2))
      + (eleventh * (10 ** 1))
      + twelveth)
  in
  printf "Part 1: %d\n" result
;;
