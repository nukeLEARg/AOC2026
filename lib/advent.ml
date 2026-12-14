open Core

let read_lines file =
  Stdio.In_channel.with_file file ~f:(fun chan ->
    let x = In_channel.input_all chan in
    String.split_lines x)
;;

let read_line file =
  Stdio.In_channel.with_file file ~f:(fun chan ->
    let x = In_channel.input_all chan in
    String.split_lines x)
  |> List.hd_exn
;;

let read_line_as_one file =
  Stdio.In_channel.with_file file ~f:(fun chan -> In_channel.input_all chan)
;;

let split_first s =
  let a = String.split ~on:' ' s in
  List.hd_exn a
;;

let square x = x *. x
let num_filter = Re.Pcre.re {|\d+|} |> Re.compile

let print_string_list lst =
  let () = Printf.printf "\n[" in
  List.iter ~f:(Printf.printf "\"%s\", ") lst;
  Printf.printf "]\n"
;;

let print_char_list2 (chars : char list list) : unit =
  List.iter chars ~f:(fun clist ->
    let () = Printf.printf "\n[" in
    List.iter ~f:(Printf.printf "\"%c\", ") clist;
    Printf.printf "]\n")
;;

let print_int_list lst =
  Printf.printf "\n[";
  List.iter ~f:(Printf.printf "%d; ") lst;
  Printf.printf "]\n"
;;

let print_int_pairs pairs =
  List.iter ~f:(fun (x, y) -> Printf.printf "(%d, %d)\n" x y) pairs
;;

let print_int_triple triple =
  List.iter ~f:(fun (x, y, z) -> Printf.printf "(%d, %d, %d)\n" x y z) triple
;;

let add_pairs (a1, b1) (a2, b2) = a1 + a2, b1 + b2
let pairs_equal (a1, b1) (a2, b2) = a1 = a2 && b1 = b2

let remove_at_index lst index =
  let rec aux i = function
    | [] -> [] (* If the list is empty, return the empty list *)
    | _x :: xs when i = index ->
      xs (* If the index matches, return the tail of the list *)
    | x :: xs -> x :: aux (i + 1) xs (* Otherwise, keep the element and recurse *)
  in
  aux 0 lst (* Start the recursion with index 0 *)
;;

let rec split_on_empty before lst =
  match lst with
  | [] -> before, []
  | "" :: rest -> List.rev before, rest
  | x :: rest -> split_on_empty (x :: before) rest
;;

let construct_char_grid (s : string list) =
  List.map s ~f:(fun s -> Stdlib.String.to_seq s |> Stdlib.Array.of_seq) |> Array.of_list
;;

let find_char_coordinates search_char grid =
  let find_row row_index row =
    let row_length = String.length row in
    let rec find_col col_index acc =
      if col_index >= row_length
      then acc
      else (
        let acc =
          if Char.equal row.[col_index] search_char
          then (row_index, col_index) :: acc
          else acc
        in
        find_col (col_index + 1) acc)
    in
    find_col 0 []
  in
  let rec find_in_grid row_index rows acc =
    match rows with
    | [] -> List.rev acc
    | row :: rest ->
      let row_coords = find_row row_index row in
      find_in_grid (row_index + 1) rest (row_coords @ acc)
  in
  find_in_grid 0 grid []
;;

let print_2d_array arr =
  Array.iter
    ~f:(fun row ->
      Array.iter ~f:(Printf.printf "%c ") row;
      (* Print each character in the row *)
      Printf.printf "\n" (* Newline after each row *))
    arr
;;

let char_grid_to_string_grid charr =
  Array.to_list
    (Array.map charr ~f:(fun arr -> String.init (Array.length arr) ~f:(Array.get arr)))
;;

module IntTripleComparator = struct
  module T = struct
    type t = int * int * int

    let compare (a1, b1, c1) (a2, b2, c2) =
      match Int.compare a1 a2 with
      | 0 ->
        (match Int.compare b1 b2 with
         | 0 -> Int.compare c1 c2
         | other -> other)
      | other -> other
    ;;

    let sexp_of_t (a, b, c) =
      Sexp.List [ Int.sexp_of_t a; Int.sexp_of_t b; Int.sexp_of_t c ]
    ;;

    let t_of_sexp = function
      | Sexp.List [ a; b; c ] -> Int.t_of_sexp a, Int.t_of_sexp b, Int.t_of_sexp c
      | _ -> failwith "Invalid S-expression for int * int * int"
    ;;
  end

  include T
  include Comparator.Make (T)
end

let count_digits n =
  if n = 0 then 1 else int_of_float (Float.log10 (Float.abs (float_of_int n))) + 1
;;

let concat_integers a b =
  let num_digits_b = count_digits b in
  (a * Int.pow 10 num_digits_b) + b
;;

let split_number n =
  let digits = count_digits n in
  let half_digits = digits / 2 in
  let divisor = Int.pow 10 half_digits in
  let left = n / divisor in
  let right = n mod divisor in
  left, right
;;

module Pos = struct
  type t = int * int [@@deriving hash]

  let compare (x1, y1) (x2, y2) =
    match Int.compare x1 x2 with
    | 0 -> Int.compare y1 y2
    | c -> c
  ;;

  let equal p1 p2 = compare p1 p2 = 0

  let sexp_of_t (x, y) =
    Sexp.List [ Sexp.Atom (Int.to_string x); Sexp.Atom (Int.to_string y) ]
  ;;

  let t_of_sexp = function
    | Sexp.List [ Sexp.Atom x; Sexp.Atom y ] -> Int.of_string x, Int.of_string y
    | _ -> failwith "Invalid position sexp"
  ;;

  let add (x1, y1) (x2, y2) = x1 + x2, y1 + y2
  let sub (x1, y1) (x2, y2) = x1 - x2, y1 - y2
  let muli (x1, y1) m = x1 * m, y1 * m

  let midpoint (x1, y1) (x2, y2) =
    let dx = (x2 - x1) / 2 in
    let dy = (y2 - y1) / 2 in
    add (x1, y1) (dx, dy)
  ;;
end

module PosComparator = struct
  include Pos
  include Comparator.Make (Pos)
end

module PosSet = Set.Make (PosComparator)

module PosList = struct
  type t = Pos.t list [@@deriving compare, hash, sexp_of, equal]
end

let string_to_pos (str : string) : Pos.t =
  let split = String.split str ~on:',' in
  let x = List.hd_exn split |> Int.of_string in
  let y = List.nth_exn split 1 |> Int.of_string in
  x, y
;;

let grid_lim grid = Array.length grid.(0), Array.length grid

let repeat_helper_fi f (i : int) (increment : int) (count : int) =
  let terminate = i + (increment * count) in
  let rec aux i =
    if i > terminate
    then f i
    else (
      f i;
      aux (i + increment))
  in
  aux i
;;

let add_tuples (a, b) (c, d) = a + c, b + d
let man_dist (a, b) (c, d) = abs (a - c) + abs (b - d)

let permutations lst =
  let rec aux x = function
    | [] -> [ [ x ] ]
    | hd :: tl as l -> (x :: l) :: List.map (aux x tl) ~f:(fun t -> hd :: t)
  in
  List.fold lst ~init:[ [] ] ~f:(fun acc x -> List.bind acc ~f:(aux x))
;;

let rec gcd a b = if b = 0 then a else gcd b (a mod b)
let lcm a b = a * b / gcd a b
let lcm_list nums = List.fold nums ~init:1 ~f:lcm

let reduce_vector ((dx, dy) : int * int) : int * int =
  if dx = 0 && dy = 0
  then 0, 0
  else (
    let g = gcd (abs dx) (abs dy) in
    dx / g, dy / g)
;;

let int_to_bool (n : int) : bool =
  if n = 0 then false else if n = 1 then true else failwith "Ur being stupid with bools"
;;

let bool_to_int (b : bool) : int = if b then 1 else 0

let find_bounds map =
  if Map.is_empty map
  then 0, 0, 0, 0 (* min_x, max_x, min_y, max_y *)
  else
    Map.fold
      map
      ~init:(Int.max_value, Int.min_value, Int.max_value, Int.min_value)
      ~f:(fun ~key:(x, y) ~data:_ (min_x, max_x, min_y, max_y) ->
        min min_x x, max max_x x, min min_y y, max max_y y)
;;

let print_map map =
  let min_x, max_x, min_y, max_y = find_bounds map in
  for y = min_y to max_y do
    for x = min_x to max_x do
      let char : char =
        match Map.find map (x, y) with
        | Some b -> if b then '#' else ' '
        | None -> ' '
      in
      Out_channel.output_char stdout char
    done;
    Out_channel.newline stdout
  done;
  Out_channel.newline stdout
;;

let is_even n = if n mod 2 = 0 then true else false

let rec sumlist l =
  match l with
  | [] -> 0 (* Base case: the sum of an empty list is 0 *)
  | hd :: tl -> hd + sumlist tl (* Recursive case: add the head to the sum of the tail *)
;;

let rec matrix_transpose list_of_lists =
  match list_of_lists with
  | [] :: _ -> []
  | rows ->
    let first_col = List.map ~f:List.hd_exn rows in
    let rest_matrix = List.map ~f:List.tl_exn rows in
    first_col :: matrix_transpose rest_matrix
;;

module Vec3 = struct
  type t =
    { x : float
    ; y : float
    ; z : float
    }

  let dist t1 t2 =
    let dx = t1.x -. t2.x in
    let dy = t1.y -. t2.y in
    let dz = t1.z -. t2.z in
    Float.hypot dx (Float.hypot dy dz)
  ;;

  let dist_sq t1 t2 =
    let dx = t1.x -. t2.x in
    let dy = t1.y -. t2.y in
    let dz = t1.z -. t2.z in
    (dx *. dx) +. (dy *. dy) +. (dz *. dz)
  ;;

  let parse_string (str : string) : t =
    match String.split str ~on:',' |> List.map ~f:float_of_string with
    | x :: y :: z :: _ -> { x; y; z }
    | _ -> raise (Invalid_argument "bad position data")
  ;;

  let print t = printf "(%f,%f,%f)" t.x t.y t.z
end

let rec perms_of_length k lst =
  if k <= 0
  then [ [] ]
  else
    let open List.Let_syntax in
    let%bind x = lst in
    let%map p = perms_of_length (k - 1) lst in
    x :: p
;;

let perms_up_to max_len lst =
  List.range ~stop:`inclusive 0 max_len
  |> List.concat_map ~f:(fun k -> perms_of_length k lst)
;;

let rref ?num_vars (mat : Q.t array array) : unit =
  let m = Array.length mat in
  if m = 0
  then ()
  else (
    let total_cols = Array.length mat.(0) in
    let cols = Option.value num_vars ~default:total_cols in
    let pivot_row = ref 0 in
    for col = 0 to cols - 1 do
      if !pivot_row < m
      then (
        let found = ref None in
        let r = ref !pivot_row in
        while !r < m && Option.is_none !found do
          if not (Q.equal mat.(!r).(col) Q.zero) then found := Some !r;
          incr r
        done;
        match !found with
        | None -> ()
        | Some pr ->
          let tmp = mat.(!pivot_row) in
          mat.(!pivot_row) <- mat.(pr);
          mat.(pr) <- tmp;
          let prow = mat.(!pivot_row) in
          let p = prow.(col) in
          for j = col to total_cols - 1 do
            prow.(j) <- Q.div prow.(j) p
          done;
          for i = 0 to m - 1 do
            if i <> !pivot_row
            then (
              let factor = mat.(i).(col) in
              if not (Q.equal factor Q.zero)
              then (
                let irow = mat.(i) in
                for j = col to total_cols - 1 do
                  irow.(j) <- Q.sub irow.(j) (Q.mul factor prow.(j))
                done))
          done;
          incr pivot_row)
    done)
;;
