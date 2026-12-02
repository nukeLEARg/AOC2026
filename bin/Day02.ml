open Core
open Advent

let colorsmod = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> failwith "bad character"
;;

let walkbot (ins : char list) : int =
  let rec aux (i : int) (ins : char list) : int =
    match ins with
    | c :: ins ->
      let move = (colorsmod c - i) % 6 in
      if Int.equal move 0 then aux (i + 6) ins else aux (i + move) ins
    | [] -> i
  in
  aux 0 ins
;;

let () =
  let ins = read_lines "./inputs/d02/input.txt" |> List.hd_exn |> String.to_list in
  let res = walkbot ins in
  let longins =
    List.sort ins ~compare:(fun c1 c2 ->
      Int.compare (-colorsmod c1 % 6) (-colorsmod c2 % 6))
  in
  let res2 = walkbot longins in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
