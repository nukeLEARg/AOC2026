open Core
open Advent

type location =
  | Known of Pos.t
  | Offset of Pos.t * string
  | Midpoint of string * string

type waypoint =
  { id : string
  ; location : location
  }

let line_to_waypoint (str : string) : waypoint =
  let split = String.split ~on:' ' str |> List.to_array in
  let id = split.(0) in
  let location =
    match split.(2) with
    | "at" -> Known (string_to_pos split.(3))
    | "between" -> Midpoint (split.(3), split.(5))
    | loc -> Offset (string_to_pos loc, split.(4))
  in
  { id; location }
;;

let solve_all_possible (ways : waypoint list) =
  let foundtbl : (string, Pos.t) Hashtbl.t = Hashtbl.create (module String) in
  let lways =
    List.filter ways ~f:(fun { id; location } ->
      match location with
      | Known data ->
        Hashtbl.add_exn foundtbl ~key:id ~data;
        false
      | _ -> true)
  in
  let rec aux (lways : waypoint list) =
    let next =
      List.filter lways ~f:(fun { id; location } ->
        match location with
        | Offset (offset, str) ->
          let x = Hashtbl.find foundtbl id in
          let y = Hashtbl.find foundtbl str in
          (match x, y with
           | Some _, Some _ -> false
           | None, Some y ->
             Hashtbl.add_exn foundtbl ~key:id ~data:(Pos.add y offset);
             false
           | Some x, None ->
             Hashtbl.add_exn foundtbl ~key:str ~data:(Pos.sub x offset);
             false
           | _ -> true)
        | Midpoint (str1, str2) ->
          let z = Hashtbl.find foundtbl id in
          let x = Hashtbl.find foundtbl str1 in
          let y = Hashtbl.find foundtbl str2 in
          (match z, x, y with
           | Some _, Some _, Some _ -> false
           | None, Some x, Some y ->
             Hashtbl.add_exn foundtbl ~key:id ~data:(Pos.midpoint x y);
             false
           | Some z, None, Some y ->
             let key = str1 in
             let data = Pos.sub (Pos.muli z 2) y in
             Hashtbl.add_exn foundtbl ~key ~data;
             false
           | Some z, Some x, None ->
             let key = str2 in
             let data = Pos.sub (Pos.muli z 2) x in
             Hashtbl.add_exn foundtbl ~key ~data;
             false
           | _ -> true)
        | _ -> true)
    in
    if List.length next = List.length lways then next else aux next
  in
  foundtbl, aux lways
;;

let bfs (tbl : (string, string list) Hashtbl.t) (start : string) : string Hash_set.t =
  let dists = Hash_set.create (module String) in
  let queue = Queue.create () in
  Hash_set.add dists start;
  Queue.enqueue queue start;
  let rec aux () =
    match Queue.dequeue queue with
    | None -> ()
    | Some wp ->
      let links = Hashtbl.find_exn tbl wp in
      List.iter links ~f:(fun link ->
        if not (Hash_set.mem dists link)
        then (
          Hash_set.add dists link;
          Queue.enqueue queue link));
      aux ()
  in
  aux ();
  dists
;;

let make_adjacency_t
      (waypoints : waypoint list)
      (foundtbl : (string, Pos.t) Base.Hashtbl.t)
  : (string, string list) Hashtbl.t
  =
  let adj = Hashtbl.create (module String) in
  let rec aux (wps : waypoint list) : unit =
    match wps with
    | [] -> ()
    | wp :: rest ->
      (match wp.location with
       | Known _ -> ()
       | Offset (_, id) ->
         Hashtbl.update adj wp.id ~f:(function
           | None -> [ id ]
           | Some l -> id :: l);
         Hashtbl.update adj id ~f:(function
           | None -> [ wp.id ]
           | Some l -> wp.id :: l)
       | Midpoint (id1, id2) ->
         Hashtbl.update adj wp.id ~f:(function
           | None -> [ id1; id2 ]
           | Some l -> id1 :: id2 :: l);
         Hashtbl.update adj id1 ~f:(function
           | None -> [ id2; wp.id ]
           | Some l -> id2 :: wp.id :: l);
         Hashtbl.update adj id2 ~f:(function
           | None -> [ id1; wp.id ]
           | Some l -> id1 :: wp.id :: l));
      aux rest
  in
  aux waypoints;
  Hashtbl.filter_mapi adj ~f:(fun ~key ~data ->
    if Hashtbl.mem foundtbl key
    then None
    else Some (List.filter data ~f:(fun s -> not (Hashtbl.mem foundtbl s))))
;;

let linear_solve
      (visited : string Hash_set.t)
      (waypoints : waypoint list)
      (foundtbl : (string, Pos.t) Hashtbl.t)
      (target : string)
  : Pos.t
  =
  let vars = Hash_set.to_array visited in
  let n = Array.length vars in
  let m = List.length waypoints in
  let var_to_col = Hashtbl.create (module String) in
  Array.iteri vars ~f:(fun i v -> Hashtbl.add_exn var_to_col ~key:v ~data:i);
  let x_col = Hashtbl.find_exn var_to_col target in
  let mat = Array.make_matrix ~dimx:m ~dimy:(n + 2) Q.zero in
  let add_term row var coeff =
    let c_q = Q.of_int coeff in
    match Hashtbl.find foundtbl var with
    | Some (vx, vy) ->
      row.(n) <- Q.(row.(n) - (c_q * of_int vx));
      row.(n + 1) <- Q.(row.(Int.(n + 1)) - (c_q * of_int vy))
    | None ->
      let c = Hashtbl.find_exn var_to_col var in
      row.(c) <- Q.(row.(c) + c_q)
  in
  List.iteri waypoints ~f:(fun r { id; location } ->
    let row = mat.(r) in
    match location with
    | Known _ -> ()
    | Offset ((dx, dy), str) ->
      row.(n) <- Q.of_int dx;
      row.(n + 1) <- Q.of_int dy;
      add_term row id 1;
      add_term row str (-1)
    | Midpoint (s1, s2) ->
      add_term row id 2;
      add_term row s1 (-1);
      add_term row s2 (-1));
  rref ~num_vars:n mat;
  let match_row =
    Array.find_exn mat ~f:(fun row ->
      Q.equal row.(x_col) Q.one
      && Array.for_alli row ~f:(fun j v -> j = x_col || j >= n || Q.equal v Q.zero))
  in
  Q.to_int match_row.(n), Q.to_int match_row.(n + 1)
;;

let () =
  let waypoints = read_lines "./inputs/d07/input.txt" |> List.map ~f:line_to_waypoint in
  let foundtbl, remaining = solve_all_possible waypoints in
  let resx, resy = Hashtbl.find_exn foundtbl "SHOVEL" in
  let adj = make_adjacency_t remaining foundtbl in
  let visited = bfs adj "X" in
  let filtered_points =
    List.filter remaining ~f:(fun { id; location } ->
      match location with
      | Known _ -> Hash_set.mem visited id
      | Offset (_, id2) -> Hash_set.mem visited id || Hash_set.mem visited id2
      | Midpoint (id2, id3) ->
        Hash_set.mem visited id || Hash_set.mem visited id2 || Hash_set.mem visited id3)
  in
  let res2x, res2y = linear_solve visited filtered_points foundtbl "X" in
  Printf.printf "\nPart 1: %i,%i\nPart 2: %i,%i\n" resx resy res2x res2y
;;
