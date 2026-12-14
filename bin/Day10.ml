open Core
open Advent

type dir =
  | Up
  | Down
  | Left
  | Right

let dirmod = function
  | Up -> 0, -1
  | Down -> 0, 1
  | Left -> -1, 0
  | Right -> 1, 0
;;

let all_dirs = [ 0, 1; 0, -1; -1, 0; 1, 0 ]
let all_dirs' = [ Up; Down; Left; Right ]

let neighborcheck (region : char array array) (pos : Pos.t) : Pos.t list =
  List.fold all_dirs ~init:[] ~f:(fun acc dmod ->
    let nx, ny = Pos.add dmod pos in
    match region.(ny).(nx) with
    | '@' | '.' | 'S' -> (nx, ny) :: acc
    | _ -> acc)
;;

let find_bots_shelters_sub (region : char array array) : (Pos.t list * Pos.t list) list =
  let visited = Hash_set.create (module Pos) in
  Array.foldi region ~init:[] ~f:(fun y acc arr ->
    Array.foldi arr ~init:acc ~f:(fun x acc n ->
      match n with
      | '@' when not (Hash_set.mem visited (x, y)) ->
        let queue : Pos.t Queue.t = Queue.create () in
        Hash_set.add visited (x, y);
        Queue.enqueue queue (x, y);
        let rec aux ((bots, shelters) : Pos.t list * Pos.t list) =
          match Queue.dequeue queue with
          | None -> List.sort bots ~compare:Pos.compare, shelters
          | Some (x, y) ->
            let r =
              match region.(y).(x) with
              | '@' -> (x, y) :: bots, shelters
              | 'S' -> bots, (x, y) :: shelters
              | _ -> bots, shelters
            in
            let neighbors = neighborcheck region (x, y) in
            List.iter neighbors ~f:(fun n ->
              if not (Hash_set.mem visited n)
              then (
                Hash_set.add visited n;
                Queue.enqueue queue n));
            aux r
        in
        aux ([], []) :: acc
      | _ -> acc))
;;

let bfs_solve (region : char array array) (bots : Pos.t list) (shelterset : Pos.t list)
  : Pos.t list * int
  =
  let visited = Hash_set.create (module PosList) in
  Hash_set.add visited bots;
  let queue = Queue.create () in
  Queue.enqueue queue (bots, 0);
  let rec aux () =
    let bots, steps = Queue.dequeue_exn queue in
    if List.for_all bots ~f:(List.mem shelterset ~equal:Pos.equal)
    then bots, steps
    else (
      List.iteri bots ~f:(fun i b ->
        let nbors = neighborcheck region b in
        List.iter nbors ~f:(fun n ->
          if not (List.mem bots n ~equal:Pos.equal)
          then (
            let nstate =
              List.mapi bots ~f:(fun i' b' -> if i = i' then n else b')
              |> List.sort ~compare:Pos.compare
            in
            if not (Hash_set.mem visited nstate)
            then (
              Hash_set.add visited nstate;
              Queue.enqueue queue (nstate, steps + 1)))));
      aux ())
  in
  aux ()
;;

let region_p1solve (region : char array array) : int =
  let subregions = find_bots_shelters_sub region in
  let steps =
    List.fold subregions ~init:0 ~f:(fun acc (bots, shelters) ->
      let _, steps = bfs_solve region bots shelters in
      acc + steps)
  in
  steps
;;

let find_bots_shelters (region : char array array) : Pos.t list * Pos.t list =
  let b, s =
    Array.foldi region ~init:([], []) ~f:(fun y acc arr ->
      Array.foldi arr ~init:acc ~f:(fun x (bacc, sacc) n ->
        match n with
        | 'S' -> bacc, (x, y) :: sacc
        | '@' -> (x, y) :: bacc, sacc
        | _ -> bacc, sacc))
  in
  List.sort b ~compare:Pos.compare, s
;;

let bot_simul_move (region : char array array) (bots : Pos.t list) (dir : dir)
  : Pos.t list
  =
  let dmod = dirmod dir in
  (match dir with
   | Up -> List.sort bots ~compare:(fun (_, y1) (_, y2) -> Int.compare y1 y2)
   | Down -> List.sort bots ~compare:(fun (_, y1) (_, y2) -> Int.compare y2 y1)
   | Left -> List.sort bots ~compare:(fun (x1, _) (x2, _) -> Int.compare x1 x2)
   | Right -> List.sort bots ~compare:(fun (x1, _) (x2, _) -> Int.compare x2 x1))
  |> List.fold ~init:[] ~f:(fun acc b ->
    let nx, ny = Pos.add dmod b in
    match region.(ny).(nx) with
    | ('.' | 'S' | '@') when not (List.mem acc (nx, ny) ~equal:Pos.equal) ->
      (nx, ny) :: acc
    | _ -> b :: acc)
  |> List.sort ~compare:Pos.compare
;;

let distance_grid (region : char array array) (shelters : Pos.t list) : int array array =
  let dist =
    Array.make_matrix ~dimx:(Array.length region) ~dimy:(Array.length region.(0)) (-1)
  in
  let queue = Queue.create () in
  List.iter shelters ~f:(fun (sx, sy) ->
    dist.(sy).(sx) <- 0;
    Queue.enqueue queue (sx, sy));
  let rec aux () =
    match Queue.dequeue queue with
    | None -> ()
    | Some (x, y) ->
      let d = dist.(y).(x) in
      let neighbors = neighborcheck region (x, y) in
      List.iter neighbors ~f:(fun (nx, ny) ->
        match dist.(ny).(nx) with
        | -1 ->
          dist.(ny).(nx) <- d + 1;
          Queue.enqueue queue (nx, ny)
        | _ -> ());
      aux ()
  in
  aux ();
  dist
;;

let max_h (dist : int array array) (bots : Pos.t list) : int * int =
  List.fold bots ~init:(0, 0) ~f:(fun (best, sum) (x, y) ->
    let d = dist.(y).(x) in
    Int.max best d, sum + d)
;;

let astar_solve (region : char array array) (bots : Pos.t list) (shelters : Pos.t list)
  : int
  =
  let dist = distance_grid region shelters in
  let queue =
    Pairing_heap.create
      ~cmp:(fun (f, sum_d, _, _) (f', sum_d', _, _) ->
        match Int.compare f f' with
        | 0 -> Int.compare sum_d sum_d'
        | c -> c)
      ()
  in
  let best = Hashtbl.create (module PosList) in
  let h, sum_d = max_h dist bots in
  Hashtbl.add_exn best ~key:bots ~data:0;
  Pairing_heap.add queue (h, sum_d, 0, bots);
  let rec aux () =
    match Pairing_heap.pop queue with
    | None -> failwith "idk"
    | Some (f, sum_d, g, bots) ->
      if Hashtbl.find best bots |> Option.value ~default:Int.max_value < g
      then aux ()
      else if f = g
      then f, sum_d, g, bots
      else (
        List.iter all_dirs' ~f:(fun d ->
          let nstate = bot_simul_move region bots d in
          if PosList.equal nstate bots
          then ()
          else (
            let ng = g + 1 in
            match Hashtbl.find best nstate with
            | None ->
              Hashtbl.add_exn best ~key:nstate ~data:ng;
              let nh, nsum = max_h dist nstate in
              Pairing_heap.add queue (nh + ng, nsum, ng, nstate)
            | Some og when ng < og ->
              Hashtbl.update best nstate ~f:(fun _ -> ng);
              let nh, nsum = max_h dist nstate in
              Pairing_heap.add queue (nh + ng, nsum, ng, nstate)
            | Some _ -> ()));
        aux ())
  in
  let _, _, g, _ = aux () in
  g
;;

let region_p2solve (region : char array array) : int =
  let bots, shelter = find_bots_shelters region in
  astar_solve region bots shelter
;;

let () =
  let regions =
    read_lines "./inputs/d10/input.txt"
    |> List.group ~break:(fun s1 s2 -> String.is_empty s1 || String.is_empty s2)
    |> List.filter ~f:(fun l ->
      match l with
      | [ "" ] -> false
      | _ -> true)
    |> List.map ~f:(List.map ~f:String.to_array)
    |> List.map ~f:List.to_array
  in
  let res =
    List.fold regions ~init:1 ~f:(fun acc region -> acc * region_p1solve region)
  in
  let res2 =
    List.fold regions ~init:1 ~f:(fun acc region -> acc * region_p2solve region)
  in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
