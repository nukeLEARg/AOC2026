open Core
open Advent

let () =
  let ids =
    read_lines "./inputs/d01/input.txt"
    |> List.sort_and_group ~compare:String.compare
    |> List.map ~f:(fun id -> List.hd_exn id |> Int.of_string, List.length id)
    |> List.sort ~compare:(fun (_, c1) (_, c2) -> Int.descending c1 c2)
  in
  let res =
    match ids with
    | (x, _) :: (y, _) :: (z, _) :: _ -> x * y * z
    | _ -> failwith "less than 3 elements in list"
  in
  let res2 =
    match ids |> List.rev with
    | (x, _) :: (y, _) :: (z, _) :: _ -> x * y * z
    | _ -> failwith "less than 3 elements in list"
  in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
