open Core
open Advent

let parse_light (str : string) : int * int list =
  match String.split str ~on:'-' with
  | light :: [ links ] ->
    Int.of_string light, String.split links ~on:',' |> List.map ~f:Int.of_string
  | _ -> failwith "parse fail"
;;

let make_map_links (lights : (int * int list) list) : (int, int Hash_set.t) Hashtbl.t =
  let tbl = Hashtbl.create (module Int) in
  List.iter lights ~f:(fun (light, links) ->
    let out =
      Hashtbl.find_or_add tbl light ~default:(fun () -> Int.Hash_set.create ~size:4 ())
    in
    List.iter links ~f:(fun link ->
      Hash_set.add out link;
      let inner =
        Hashtbl.find_or_add tbl link ~default:(fun () -> Int.Hash_set.create ~size:4 ())
      in
      Hash_set.add inner light));
  tbl
;;

let find_dists (tbl : (int, int Hash_set.t) Hashtbl.t) (start : int) (size : int)
  : (int, int) Hashtbl.t
  =
  let dists = Hashtbl.create (module Int) ~size in
  let queue = Queue.create () in
  Hashtbl.add_exn dists ~key:start ~data:0;
  Queue.enqueue queue start;
  let rec aux () =
    match Queue.dequeue queue with
    | None -> ()
    | Some light ->
      let d = Hashtbl.find_exn dists light in
      let links = Hashtbl.find_exn tbl light in
      Hash_set.iter links ~f:(fun link ->
        if not (Hashtbl.mem dists link)
        then (
          Hashtbl.add_exn dists ~key:link ~data:(d + 1);
          Queue.enqueue queue link));
      aux ()
  in
  aux ();
  dists
;;

let map_the_grid (tbl : (int, int Hash_set.t) Hashtbl.t) : int array array =
  let light_count = Hashtbl.length tbl in
  let grid_size = Float.of_int light_count |> sqrt |> Int.of_float in
  let corners =
    Hashtbl.fold tbl ~init:[] ~f:(fun ~key ~data acc ->
      if Hash_set.length data = 2 then key :: acc else acc)
  in
  let c1 = List.hd_exn corners in
  let c1_dist = find_dists tbl c1 light_count in
  let c2 =
    List.find_exn corners ~f:(fun id ->
      let d = Hashtbl.find_exn c1_dist id in
      d = grid_size - 1)
  in
  let c2_dist = find_dists tbl c2 light_count in
  let grid = Array.make_matrix ~dimx:grid_size ~dimy:grid_size 0 in
  Hashtbl.iteri c1_dist ~f:(fun ~key ~data:d1 ->
    let d2 = Hashtbl.find_exn c2_dist key in
    let x = (d1 - d2 + (grid_size - 1)) / 2 in
    let y = (d1 + d2 - (grid_size - 1)) / 2 in
    grid.(y).(x) <- key);
  grid
;;

let rotate_grid_solve (grid : int array array) (test : bool) : int * int =
  let id1t = if test then 11, 20 else 47, 30 in
  let id2t = if test then 10, 22 else 29, 59 in
  let id3t = if test then 12, 20 else 56, 35 in
  let target = if test then 7 else 2026 in
  let transforms =
    [ (fun (x, y) -> x, y)
    ; (fun (x, y) -> -y, x)
    ; (fun (x, y) -> -x, -y)
    ; (fun (x, y) -> y, -x)
    ; (fun (x, y) -> -x, y)
    ; (fun (x, y) -> y, x)
    ; (fun (x, y) -> x, -y)
    ; (fun (x, y) -> -y, -x)
    ]
  in
  let find_pos (search : int) : int * int =
    Array.find_mapi_exn grid ~f:(fun y row ->
      Array.find_mapi row ~f:(fun x id -> if id = search then Some (x, y) else None))
  in
  let id1a = find_pos 1 in
  let id2a = find_pos 2 in
  let id3a = find_pos 3 in
  let target_a = find_pos target in
  List.find_map_exn transforms ~f:(fun tr ->
    let tx1, ty1 = tr id1a in
    let dx = fst id1t - tx1 in
    let dy = snd id1t - ty1 in
    let shift (pos : int * int) : int * int =
      let tx, ty = tr pos in
      tx + dx, ty + dy
    in
    let id2b = shift id2a |> Tuple2.equal id2t ~eq1:Int.equal ~eq2:Int.equal in
    let id3b = shift id3a |> Tuple2.equal id3t ~eq1:Int.equal ~eq2:Int.equal in
    if id2b && id3b then Some (shift target_a) else None)
;;

let () =
  let links = read_lines "./inputs/d06/input.txt" |> List.map ~f:parse_light in
  let grid = make_map_links links |> map_the_grid in
  let grid_size = Array.length grid in
  let res = grid.(grid_size / 2).(grid_size / 2) in
  let res2x, res2y = rotate_grid_solve grid false in
  Printf.printf "\nPart 1: %i\nPart 2: %i,%i\n" res res2x res2y
;;
