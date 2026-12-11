open Core
open Advent

type dir =
  | Up
  | Down
  | Left
  | Right

let opposite = function
  | Up -> Down
  | Down -> Up
  | Left -> Right
  | Right -> Left
;;

let all_dirs = [ Up; Down; Left; Right ]

let dirmod = function
  | Up -> 0, -1
  | Down -> 0, 1
  | Left -> -1, 0
  | Right -> 1, 0
;;

type status =
  | Connect
  | Blocked
  | Unknown

type tile =
  | Obstruction
  | Damaged
  | Trace of dir * dir

let parse = function
  | '#' -> Obstruction
  | '.' -> Damaged
  | '|' -> Trace (Up, Down)
  | '-' -> Trace (Left, Right)
  | 'F' -> Trace (Down, Right)
  | '7' -> Trace (Down, Left)
  | 'L' -> Trace (Up, Right)
  | 'J' -> Trace (Up, Left)
  | _ -> failwith "bad parse"
;;

let d_time = function
  | Trace (Up, Down) -> 2
  | Trace (Left, Right) -> 3
  | Trace (Down, Right) -> 5
  | Trace (Down, Left) -> 7
  | Trace (Up, Right) -> 11
  | Trace (Up, Left) -> 13
  | _ -> 0
;;

let neighbor_check (traces : tile array array) ((x, y) : Pos.t) : dir list * dir list =
  let grid_height = Array.length traces in
  let grid_width = Array.length traces.(0) in
  let dir_status =
    List.map all_dirs ~f:(fun d ->
      let dir = dirmod d in
      let dx, dy = Pos.add (x, y) dir in
      if dx >= grid_width || dy >= grid_height || dx < 0 || dy < 0
      then Blocked, d
      else (
        match traces.(dy).(dx) with
        | Obstruction -> Blocked, d
        | Damaged -> Unknown, d
        | Trace (d1, d2) ->
          if opposite d1 |> phys_equal d || opposite d2 |> phys_equal d
          then Connect, d
          else Blocked, d))
  in
  let must_list =
    List.filter_map dir_status ~f:(fun s ->
      match s with
      | Connect, d -> Some d
      | _ -> None)
  in
  let can_list =
    List.filter_map dir_status ~f:(fun s ->
      match s with
      | Connect, d -> Some d
      | Unknown, d -> Some d
      | _ -> None)
  in
  must_list, can_list
;;

let solve_board_basic (traces : tile array array) : tile array array =
  let rec aux () : unit =
    let b = ref false in
    Array.iteri traces ~f:(fun y arr ->
      Array.iteri arr ~f:(fun x t ->
        if phys_equal t Damaged
        then (
          match neighbor_check traces (x, y) with
          | [ d1; d2 ], _ ->
            traces.(y).(x) <- Trace (d1, d2);
            b := true
          | _, [ d1; d2 ] ->
            traces.(y).(x) <- Trace (d1, d2);
            b := true
          | _ -> ())));
    if !b then aux () else ()
  in
  aux ();
  traces
;;

let print_time (traces : tile array array) : int =
  Array.foldi traces ~init:0 ~f:(fun y acc arr ->
    acc
    + Array.foldi arr ~init:0 ~f:(fun x acc d ->
      let base = d_time d in
      let pos_factor = 1 + y + (x * 1000) in
      acc + (base * pos_factor)))
;;

let board_check (traces : tile array array) : bool =
  let rec aux () : bool =
    let b = ref false in
    let er = ref false in
    Array.iteri traces ~f:(fun y arr ->
      Array.iteri arr ~f:(fun x t ->
        if phys_equal t Damaged
        then (
          match neighbor_check traces (x, y) with
          | [ d1; d2 ], _ ->
            traces.(y).(x) <- Trace (d1, d2);
            b := true
          | _, [ d1; d2 ] ->
            traces.(y).(x) <- Trace (d1, d2);
            b := true
          | must, can when List.length must > 2 || List.length can < 2 -> er := true
          | _ -> ())));
    if !er then false else if !b then aux () else true
  in
  aux ()
;;

let loop_check (traces : tile array array) (non_obs : int) : bool =
  let visited = Hash_set.create (module Pos) in
  let valid = ref true in
  let rec walker (opos : Pos.t) (pos : Pos.t) (d : dir) (count : int) : unit =
    let nx, ny = dirmod d |> Pos.add pos in
    match traces.(ny).(nx) with
    | Trace _ when Pos.equal (nx, ny) opos ->
      if count = non_obs then () else valid := false
    | Trace (d1, d2) ->
      Hash_set.add visited (nx, ny);
      let pdir = opposite d in
      if phys_equal d1 pdir
      then walker opos (nx, ny) d2 (count + 1)
      else walker opos (nx, ny) d1 (count + 1)
    | _ -> ()
  in
  Array.iteri traces ~f:(fun y arr ->
    Array.iteri arr ~f:(fun x t ->
      if !valid
      then (
        match t with
        | Trace (d1, _) when not (Hash_set.mem visited (x, y)) ->
          Hash_set.add visited (x, y);
          walker (x, y) (x, y) d1 1
        | _ -> ())
      else ()));
  !valid
;;

let candidate_gen (traces : tile array array) : (Pos.t * tile list) option =
  let best = ref None in
  Array.iteri traces ~f:(fun y arr ->
    Array.iteri arr ~f:(fun x t ->
      match t with
      | Damaged ->
        let possible =
          match neighbor_check traces (x, y) with
          | [ m ], can ->
            List.filter can ~f:(fun d -> not (phys_equal d m))
            |> List.map ~f:(fun d -> if Poly.(m < d) then Trace (m, d) else Trace (d, m))
          | [], can ->
            let rec aux rest (acc : tile list) =
              match rest with
              | m :: rest -> aux rest (List.map rest ~f:(fun d -> Trace (m, d)) @ acc)
              | _ -> acc
            in
            aux can []
          | _ -> []
        in
        (match !best with
         | None -> best := Some ((x, y), possible)
         | Some (_, bpossible) ->
           if List.length bpossible > List.length possible
           then best := Some ((x, y), possible))
      | _ -> ()));
  !best
;;

let solve_board_rec (traces : tile array array) : tile array array =
  let non_obs_count =
    Array.fold traces ~init:0 ~f:(fun acc arr ->
      acc
      + Array.fold arr ~init:0 ~f:(fun acc t ->
        match t with
        | Obstruction -> acc
        | _ -> acc + 1))
  in
  let deepcopy (traces : tile array array) : tile array array =
    Array.map traces ~f:Array.copy
  in
  let rec aux (traces : tile array array) : tile array array option =
    if board_check traces && loop_check traces non_obs_count
    then (
      match candidate_gen traces with
      | Some ((x, y), candidate) ->
        List.find_map candidate ~f:(fun t ->
          let ntraces = deepcopy traces in
          ntraces.(y).(x) <- t;
          aux ntraces)
      | None -> Some traces)
    else None
  in
  match deepcopy traces |> aux with
  | Some board -> board
  | None -> failwith "ur fucked"
;;

let () =
  let traces =
    read_lines "./inputs/d09/input.txt"
    |> List.map ~f:String.to_array
    |> List.map ~f:(Array.map ~f:parse)
    |> List.to_array
  in
  let res = solve_board_basic traces |> print_time in
  let res2 = solve_board_rec traces |> print_time in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
