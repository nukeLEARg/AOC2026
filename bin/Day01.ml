open Core
open Advent

let () =
  let ids =
    read_lines "./inputs/d01/input.txt"
    |> List.map ~f:Core.Int.of_string
    |> List.sort_and_group ~compare:Int.compare
  in
  let sortedids =
    List.map ids ~f:(fun id -> List.hd_exn id, List.length id)
    |> List.sort ~compare:(fun (_, c1) (_, c2) -> Int.descending c1 c2)
  in
  let res =
    match sortedids with
    | (x, _) :: (y, _) :: (z, _) :: _ -> x * y * z
    | _ -> failwith "bad parse"
  in
  let res2 =
    match sortedids |> List.rev with
    | (x, _) :: (y, _) :: (z, _) :: _ -> x * y * z
    | _ -> failwith "bad parse"
  in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
