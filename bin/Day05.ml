open Core
open Advent

type instruction =
  | Append of int
  | Mul of int
  | Div of int
  | Swap of int * int
  | Oct
  | Del

let gen_ins (s : string) : instruction =
  match s.[1] with
  | 'o' -> Oct
  | 'b' -> Del
  | '*' -> Mul (Char.get_digit_exn s.[2])
  | '/' -> Div (Char.get_digit_exn s.[2])
  | _ ->
    (match s.[2] with
     | '-' ->
       let a = Char.get_digit_exn s.[1] in
       let b = Char.get_digit_exn s.[4] in
       Swap (a, b)
     | ']' -> Append (Char.get_digit_exn s.[1])
     | _ -> failwith "bad parse")
;;

let eval_ins (ins : instruction) (v : int) : int =
  match ins with
  | Append x -> (v * 10) + x
  | Mul x -> v * x
  | Div x -> v / x
  | Swap (a, b) ->
    let rec swap x =
      if x = 0
      then 0
      else (
        let d = x mod 10 in
        (if d = a then b else d) + (10 * swap (x / 10)))
    in
    if v = 0 && a = 0 then b else swap v
  | Oct ->
    let rec oct x = if x = 0 then 0 else (x mod 8) + (10 * oct (x / 8)) in
    oct v
  | Del -> v / 10
;;

let reachable_nums ?(max_steps : int option) (instructions : instruction list)
  : int Hash_set.t
  =
  let found = Int.Hash_set.create () in
  let queue = Queue.create () in
  Hash_set.add found 0;
  Queue.enqueue queue (0, 0);
  let step_check steps =
    Option.value_map max_steps ~default:true ~f:(fun m -> steps < m)
  in
  let rec aux () =
    match Queue.dequeue queue with
    | None -> ()
    | Some (v, steps) ->
      if step_check steps
      then
        List.iter instructions ~f:(fun ins ->
          let next = eval_ins ins v in
          if next <= 9999 && not (Hash_set.mem found next)
          then (
            Hash_set.add found next;
            Queue.enqueue queue (next, steps + 1)));
      aux ()
  in
  aux ();
  found
;;

let () =
  let instructions =
    read_line "./inputs/d05/input.txt" |> String.split ~on:' ' |> List.map ~f:gen_ins
  in
  let res = reachable_nums ~max_steps:3 instructions |> Hash_set.fold ~init:0 ~f:( + ) in
  let res2 = reachable_nums instructions |> Hash_set.fold ~init:0 ~f:( + ) in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
