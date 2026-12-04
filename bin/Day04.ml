open Core
open Advent

let slice_check (barcode : char array) (p : int) (r : int) : bool =
  let arrlen = Array.length barcode in
  let rec aux (i : int) (c : char option) =
    if r + (i * p) >= arrlen
    then true
    else (
      match barcode.(r + (i * p)), c with
      | '?', _ -> aux (i + 1) c
      | color, None -> aux (i + 1) (Some color)
      | color, Some last_color when Char.equal last_color color -> aux (i + 1) c
      | _, Some _ -> false)
  in
  aux 0 None
;;

let period_check (barcode : char array) (p : int) : bool =
  let rec aux (r : int) : bool =
    if r >= p then true else if slice_check barcode p r then aux (r + 1) else false
  in
  aux 0
;;

let find_short (barcode : char array) : int =
  let rec aux (p : int) : int = if period_check barcode p then p else aux (p + 1) in
  aux 1
;;

let () =
  let barcodes = read_lines "./inputs/d04/input.txt" |> List.map ~f:String.to_array in
  let res = List.map barcodes ~f:find_short |> List.sum (module Int) ~f:Fn.id in
  let res2 = Array.concat barcodes |> find_short in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
