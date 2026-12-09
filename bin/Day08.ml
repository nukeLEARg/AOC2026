open Core
open Advent

let parse (lines : string list) : string * int * int =
  let seed = List.nth_exn (List.hd_exn lines |> String.split ~on:' ') 1 in
  let start = List.nth_exn (List.nth_exn lines 1 |> String.split ~on:' ') 2 in
  let length = List.nth_exn (List.nth_exn lines 2 |> String.split ~on:' ') 2 in
  seed, Int.of_string start, Int.of_string length
;;

let gen_pass (seed : string) (t_length : int) : string =
  let rec aux (acc : string) (n : int) : string =
    if String.length acc >= t_length
    then acc
    else (
      let sub = String.slice acc (n - 1) ((n * 2) - 1) |> String.rev in
      aux (acc ^ sub) (n + 1))
  in
  aux seed 1
;;

let backtrack (target_pos : int) (seed : string) : char =
  let seed_len = String.length seed in
  let find_step (pos : int) : int =
    let dist = pos - seed_len in
    let step =
      Float.iround_up_exn ((-1.0 +. sqrt (1.0 +. (8.0 *. float_of_int dist))) /. 2.0)
    in
    if step * (step + 1) / 2 < dist
    then step + 1
    else if (step - 1) * step / 2 >= dist
    then step - 1
    else step
  in
  let prev_pos (pos : int) (s : int) : int =
    let offset = pos - (seed_len + ((s - 1) * s / 2) + 1) in
    (2 * s) - 1 - offset
  in
  let rec aux (i : int) : int =
    if i <= seed_len then i else aux (prev_pos i (find_step i))
  in
  seed.[aux target_pos - 1]
;;

let () =
  let seed, start, length = read_lines "./inputs/d08/input.txt" |> parse in
  let longstring = gen_pass seed (start + length) in
  let res = String.slice longstring (start - 1) (start + length - 1) in
  let res2 =
    List.range 0 (length - 1)
    |> List.map ~f:(fun i -> backtrack (start + 100000000000000 + i) seed)
    |> String.of_list
  in
  Printf.printf "\nPart 1: %s\nPart 2: %s\n" res res2
;;
