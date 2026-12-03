open Core
open Advent

let make_set (cmap : char list list) : Pos.t Hash_set.t =
  let coords = Hash_set.create (module Pos) in
  List.iteri cmap ~f:(fun y line ->
    List.iteri line ~f:(fun x c -> if Char.equal c '#' then Hash_set.add coords (x, y)));
  coords
;;

let has_square_p1 (((x1, y1), (x2, y2)) : Pos.t * Pos.t) (coords : Pos.t Hash_set.t)
  : bool
  =
  let dx = x2 - x1 in
  let dy = y2 - y1 in
  x2 > x1
  && y2 > y1
  && dx = dy
  && Hash_set.mem coords (x1, y2)
  && Hash_set.mem coords (x2, y1)
;;

let has_square_p2 (((x1, y1), (x2, y2)) : Pos.t * Pos.t) (coords : Pos.t Hash_set.t)
  : bool
  =
  let dx = x2 - x1 in
  let dy = y2 - y1 in
  dx > 0
  && dy >= 0
  && Hash_set.mem coords (x1 - dy, y1 + dx)
  && Hash_set.mem coords (x2 - dy, y2 + dx)
;;

let count_squares (coords : Pos.t Hash_set.t) : int * int =
  let count1 = ref 0 in
  let count2 = ref 0 in
  let lst = Hash_set.to_list coords in
  let pair_list = List.cartesian_product lst lst in
  List.iter pair_list ~f:(fun posp ->
    if has_square_p1 posp coords then incr count1;
    if has_square_p2 posp coords then incr count2);
  !count1, !count2
;;

let () =
  let lines = read_lines "./inputs/d03/input.txt" |> List.map ~f:String.to_list in
  let res, res2 = make_set lines |> count_squares in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
