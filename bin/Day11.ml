open Core
open Advent

type op =
  | Add
  | Sub

type condition =
  | Lt of int
  | Gt of int
  | Any

type formula =
  { op : op
  ; condition : condition
  ; value : int
  }

let parse_form (s : string) : formula =
  let splits = String.split s ~on:' ' |> List.to_array in
  let op, value =
    match splits.(3) with
    | "+" -> Add, splits.(4) |> Int.of_string
    | "-" -> Sub, splits.(2) |> Int.of_string
    | _ -> failwith "kms"
  in
  let condition =
    if Array.length splits < 6
    then Any
    else (
      let v = splits.(8) |> Int.of_string in
      match splits.(7) with
      | ">" -> Gt v
      | "<" -> Lt v
      | _ -> failwith "kms")
  in
  { op; condition; value }
;;

let checkc (condition : condition) (i : int) : bool =
  match condition with
  | Lt v -> i < v
  | Gt v -> i > v
  | Any -> true
;;

let executef (acc : int) (form : formula) : int =
  let op =
    match form.op with
    | Add -> ( + )
    | Sub -> ( - )
  in
  if not (checkc form.condition acc) then acc else op form.value acc
;;

let reversef (form : formula) ((lo, hi) : int * int) : (int * int) list =
  let acc =
    match form.condition with
    | Lt v -> [ max lo v, hi ]
    | Gt v -> [ lo, min hi v ]
    | Any -> []
  in
  let rev =
    match form.op, form.condition with
    | Add, Lt v -> [ lo - form.value, min (hi - form.value) (v - 1) ]
    | Add, Gt v -> [ max (lo - form.value) (v + 1), hi - form.value ]
    | Add, Any -> [ lo - form.value, hi - form.value ]
    | Sub, Lt v -> [ form.value - hi, min (form.value - lo) (v - 1) ]
    | Sub, Gt v -> [ max (form.value - hi) (v + 1), form.value - lo ]
    | Sub, Any -> [ form.value - hi, form.value - lo ]
  in
  acc @ rev |> List.filter ~f:(fun (lo, hi) -> lo <= hi)
;;

let mergehelp (lohi_list : (int * int) list) : (int * int) list =
  let rec aux (rest : (int * int) list) (last : int * int) (acc : (int * int) list) =
    let llo, lhi = last in
    match rest with
    | (lo, hi) :: rest ->
      if lo <= lhi + 1
      then aux rest (llo, max hi lhi) acc
      else aux rest (lo, hi) (last :: acc)
    | _ -> last :: acc
  in
  match List.sort lohi_list ~compare:(fun (lo, _) (lo2, _) -> Int.compare lo lo2) with
  | hd :: rest -> aux rest hd []
  | _ -> []
;;

let () =
  let formulas = read_lines "./inputs/d11/input.txt" |> List.map ~f:parse_form in
  let res = List.fold formulas ~init:2026 ~f:executef in
  let res2 =
    List.rev formulas
    |> List.fold
         ~init:[ 2026, 2026 ]
         ~f:(fun acc f -> List.concat_map acc ~f:(reversef f) |> mergehelp)
    |> List.fold ~init:0 ~f:(fun acc (lo, hi) -> acc + (hi - lo + 1))
  in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
