open! Core
open Helpers

let parse s =
  let add_num map n1 n2 =
    let add_one map from to_ =
      Map.update map from ~f:(function
        | None -> Set.singleton (module Int) to_
        | Some neighbors -> Set.add neighbors to_)
    in
    add_one (add_one map n1 n2) n2 n1
  in
  String.split_lines s
  |> List.fold
       ~init:(Map.empty (module Int))
       ~f:(fun acc line ->
         match Parse.line_numbers line with
         | [] | [ _ ] -> failwith "not enough numbers on line"
         | hd :: tl ->
           List.fold tl ~init:acc ~f:(fun acc neighbor -> add_num acc hd neighbor))
;;

(* oops i misread the question lol
   
   after understanding it i've rewritten it with the fewest possible changes but i should
   rewrite this and simplify it a bunch *)
let fill_board (edge_map : Set.M(Int).t Map.M(Int).t) =
  let placed_neighbors pos ~pos_to_coord =
    Map.find_exn edge_map pos |> Set.filter ~f:(Map.mem pos_to_coord)
  in
  let n = Map.length edge_map |> Int.to_float |> Float.sqrt |> Float.to_int in
  let in_bounds coord =
    let x, y = Coordinate.xy coord in
    Int.between x ~low:0 ~high:(n - 1) && Int.between y ~low:0 ~high:(n - 1)
  in
  let is_corner_coord coord =
    let x, y = Coordinate.xy coord in
    in_bounds coord && (x = 0 || x + 1 = n) && (y = 0 || y + 1 = n)
  in
  let is_edge_coord coord =
    let x, y = Coordinate.xy coord in
    in_bounds coord
    && (not (is_corner_coord coord))
    && (x = 0 || y = 0 || x + 1 = n || y + 1 = n)
  in
  let is_inside_coord coord =
    in_bounds coord && (not (is_corner_coord coord)) && not (is_edge_coord coord)
  in
  let get_possible_positions pos ~coord_to_pos ~pos_to_coord : Set.M(Coordinate).t =
    let placed_neighbors = placed_neighbors pos ~pos_to_coord in
    let filter_to_valid_spots_for_piece_type coords =
      let num_neighbors = Map.find_exn edge_map pos |> Set.length in
      Set.filter coords ~f:(fun coord ->
        match num_neighbors with
        | 2 -> is_corner_coord coord
        | 3 -> is_edge_coord coord
        | 4 -> is_inside_coord coord
        | _ -> failwith "bad number of neighbors")
    in
    match Set.is_empty placed_neighbors with
    | true ->
      List.cartesian_product (List.range 0 n) (List.range 0 n)
      |> List.map ~f:(fun (x, y) -> Coordinate.make ~x ~y)
      |> Set.of_list (module Coordinate)
      |> filter_to_valid_spots_for_piece_type
    | false ->
      let neighbors_of_neighbors =
        Set.to_list placed_neighbors
        |> List.map ~f:(fun pos ->
          let coord = Map.find_exn pos_to_coord pos in
          Coordinate.neighbors coord |> Set.of_list (module Coordinate))
      in
      List.fold
        (List.tl_exn neighbors_of_neighbors)
        ~init:(List.hd_exn neighbors_of_neighbors)
        ~f:Set.inter
      |> Set.filter ~f:(fun coord -> not (Map.mem coord_to_pos coord))
      |> filter_to_valid_spots_for_piece_type
  in
  let next_to_place ~coord_to_pos ~pos_to_coord ~(positions : Set.M(Int).t) =
    Set.to_list positions
    |> List.find_exn ~f:(fun pos ->
      let possible_locations = get_possible_positions pos ~coord_to_pos ~pos_to_coord in
      (Map.is_empty coord_to_pos && Set.length possible_locations = 4)
      || ((not (Map.is_empty coord_to_pos)) && Set.length possible_locations = 1)
      || (Map.length coord_to_pos = 1 && Set.length possible_locations = 2))
  in
  let rec aux
            ~coord_to_pos
            ~(pos_to_coord : Coordinate.t Map.M(Int).t)
            ~remaining_positions
    =
    print_s [%message "" ~num_remaining_positions:(Set.length remaining_positions : int)];
    match Set.is_empty remaining_positions with
    | true -> Some coord_to_pos
    | false ->
      let pos =
        next_to_place ~coord_to_pos ~pos_to_coord ~positions:remaining_positions
      in
      let possible_coords = get_possible_positions pos ~coord_to_pos ~pos_to_coord in
      Set.to_list possible_coords
      |> List.find_map ~f:(fun coord ->
        aux
          ~coord_to_pos:(Map.add_exn coord_to_pos ~key:coord ~data:pos)
          ~pos_to_coord:(Map.add_exn pos_to_coord ~key:pos ~data:coord)
          ~remaining_positions:(Set.remove remaining_positions pos))
  in
  aux
    ~coord_to_pos:(Map.empty (module Coordinate))
    ~pos_to_coord:(Map.empty (module Int))
    ~remaining_positions:(Map.key_set edge_map)
  |> Option.value_exn
;;

let middle_pos board =
  let min_x, min_y, max_x, max_y =
    Map.keys board
    |> List.fold
         ~init:(Int.max_value, Int.max_value, Int.min_value, Int.min_value)
         ~f:(fun (min_x, min_y, max_x, max_y) coord ->
           let x, y = Coordinate.xy coord in
           Int.min x min_x, Int.min y min_y, Int.max x max_x, Int.max y max_y)
  in
  Map.find_exn board (Coordinate.make ~x:((min_x + max_x) / 2) ~y:((min_y + max_y) / 2))
;;

let rotate (board : int Map.M(Coordinate).t) : int Map.M(Coordinate).t =
  let n = Map.length board |> Int.to_float |> Float.sqrt |> Float.to_int in
  Map.map_keys_exn
    (module Coordinate)
    board
    ~f:(fun coord ->
      let x, y = Coordinate.xy coord in
      Coordinate.make ~x:(n - 1 - y) ~y:x)
;;

let make_flip board ~change_key =
  let n = Map.length board |> Int.to_float |> Float.sqrt |> Float.to_int in
  Map.map_keys_exn (module Coordinate) board ~f:(fun coord -> change_key coord ~n)
;;

let flip_horizontal =
  make_flip ~change_key:(fun coord ~n ->
    let x, y = Coordinate.xy coord in
    Coordinate.make ~x:(n - 1 - x) ~y)
;;

let flip_vertical =
  make_flip ~change_key:(fun coord ~n ->
    let x, y = Coordinate.xy coord in
    Coordinate.make ~x ~y:(n - 1 - y))
;;

let put_pos_at_spot board ~pos ~goal_coord =
  let px, py =
    Map.to_alist board |> List.find_exn ~f:(fun (_, p) -> pos = p) |> fst |> Coordinate.xy
  in
  let gx, gy = Coordinate.xy goal_coord in
  let dx, dy = gx - px, gy - py in
  Map.map_keys_exn
    (module Coordinate)
    board
    ~f:(fun coord ->
      let x, y = Coordinate.xy coord in
      Coordinate.make ~x:(x + dx) ~y:(y + dy))
;;

let all_fns : (int Map.M(Coordinate).t -> int Map.M(Coordinate).t) list =
  let rotations = List.range 0 4 |> List.map ~f:(fun n -> Fn.apply_n_times ~n rotate) in
  let horizontal_flip = [ (fun board -> board); flip_horizontal ] in
  let vertical_flip = [ (fun board -> board); flip_vertical ] in
  List.Cartesian_product.map3
    rotations
    horizontal_flip
    vertical_flip
    ~f:(fun rotate horizontal_flip vertical_flip ->
      fun board ->
      rotate board
      |> horizontal_flip
      |> vertical_flip
      |> put_pos_at_spot ~pos:1 ~goal_coord:(Coordinate.make ~x:47 ~y:30))
;;

let part1 s = parse s |> fill_board |> middle_pos |> Int.to_string

let part2 s =
  let board = parse s |> fill_board in
  let x, y =
    List.find_map_exn all_fns ~f:(fun fn ->
      let board = fn board in
      Option.some_if
        ([%equal: int option] (Map.find board (Coordinate.make ~x:29 ~y:59)) (Some 2)
         && [%equal: int option] (Map.find board (Coordinate.make ~x:56 ~y:35)) (Some 3))
        board)
    |> Map.to_alist
    |> List.find_exn ~f:(fun (_, p) -> p = 2026)
    |> fst
    |> Coordinate.xy
  in
  [%string "%{x#Int},%{y#Int}"]
;;
