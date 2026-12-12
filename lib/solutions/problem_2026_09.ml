open! Core
open Helpers2

module Tile = struct
  type t =
    | Obstruction
    | Damaged
    | Trace of Coordinate.t * Coordinate.t
  [@@deriving variants, sexp_of]

  let equal t1 t2 =
    match t1, t2 with
    | Obstruction, Obstruction | Damaged, Damaged -> true
    | Obstruction, (Damaged | Trace _)
    | Damaged, (Obstruction | Trace _)
    | Trace _, (Damaged | Obstruction) -> false
    | Trace (d1, d2), Trace (d3, d4) ->
      [%equal: Coordinate.t * Coordinate.t] (d1, d2) (d3, d4)
      || [%equal: Coordinate.t * Coordinate.t] (d2, d1) (d3, d4)
  ;;

  let of_char = function
    | '.' -> Damaged
    | '#' -> Obstruction
    | '|' -> Trace (Coordinate.n, Coordinate.s)
    | '-' -> Trace (Coordinate.e, Coordinate.w)
    | 'F' -> Trace (Coordinate.n, Coordinate.e)
    | '7' -> Trace (Coordinate.n, Coordinate.w)
    | 'L' -> Trace (Coordinate.s, Coordinate.e)
    | 'J' -> Trace (Coordinate.s, Coordinate.w)
    | _ -> failwith "bad char"
  ;;

  let to_char t =
    List.find_exn [ '|'; '-'; 'F'; '7'; 'L'; 'J'; '#'; '.' ] ~f:(fun c ->
      equal t (of_char c))
  ;;

  let print_time t =
    List.find
      [ '|', 2; '-', 3; 'F', 5; '7', 7; 'L', 11; 'J', 13 ]
      ~f:(fun (c, (_ : int)) -> equal t (of_char c))
    |> Option.map ~f:snd
    |> Option.value ~default:0
  ;;
end

let parse s =
  String.split_lines s
  |> List.foldi
       ~init:(Map.empty (module Coordinate))
       ~f:(fun y acc row ->
         String.foldi row ~init:acc ~f:(fun x acc c ->
           Map.add_exn acc ~key:(Coordinate.make ~x ~y) ~data:(Tile.of_char c)))
;;

let longest_loop (board : Tile.t Map.M(Coordinate).t) =
  let neighbors pos =
    match Map.find_exn board pos with
    | Trace (d1, d2) ->
      let p1, p2 = Coordinate.add d1 pos, Coordinate.add d2 pos in
      (match Map.find_exn board p1 with
       | Trace _ -> [ p1 ]
       | _ -> [])
      @
        (match Map.find_exn board p2 with
        | Trace _ -> [ p2 ]
        | _ -> [])
    | _ -> failwith "not a trace"
  in
  let visit start =
    let rec aux visited cur =
      let visited = Set.add visited cur in
      match neighbors cur with
      | [ n1; n2 ] ->
        (match Set.mem visited n1 && Set.mem visited n2 with
         | true -> visited, Set.length visited
         | false ->
           let next =
             match Set.mem visited n1 with
             | true -> n2
             | false -> n1
           in
           aux visited next)
      | _ -> visited, 0
    in
    aux (Set.empty (module Coordinate)) start
  in
  Map.fold
    board
    ~init:(Set.empty (module Coordinate), 0)
    ~f:(fun ~key:coord ~data:tile (visited, longest) ->
      match tile with
      | Damaged | Obstruction -> visited, longest
      | Trace _ ->
        (match Set.mem visited coord with
         | true -> visited, longest
         | false ->
           let new_visited, chain_length = visit coord in
           Set.union new_visited visited, Int.max chain_length longest))
  |> snd
;;

let show_board board =
  Map.keys board
  |> List.sort_and_group ~compare:(Comparable.lift [%compare: int] ~f:Coordinate.y)
  |> List.iter ~f:(fun row ->
    List.sort row ~compare:(Comparable.lift [%compare: int] ~f:Coordinate.x)
    |> List.map ~f:(Map.find_exn board)
    |> List.map ~f:Tile.to_char
    |> String.of_list
    |> print_endline)
;;

let incoming_neighbors (board : Tile.t Map.M(Coordinate).t) coord =
  Coordinate.neighbors coord
  |> Set.filter ~f:(fun neighbor_coord ->
    match Map.find board neighbor_coord with
    | None | Some (Damaged | Obstruction) -> false
    | Some (Trace (d1, d2)) ->
      [%equal: Coordinate.t] coord (Coordinate.add neighbor_coord d1)
      || [%equal: Coordinate.t] coord (Coordinate.add neighbor_coord d2))
;;

let find_tiles_that_can_be_filled (board : Tile.t Map.M(Coordinate).t) =
  Map.filter_mapi board ~f:(fun ~key:coord ~data:tile : Tile.t option ->
    match tile with
    | Trace _ | Obstruction -> None
    | Damaged ->
      let incoming = incoming_neighbors board coord |> Set.to_list in
      let could_be_connected =
        Coordinate.neighbors coord
        |> Set.filter ~f:(fun neighbor_coord ->
          match Map.find board neighbor_coord with
          | Some Damaged -> true
          | None | Some (Obstruction | Trace _) -> false)
        |> Set.to_list
      in
      (match incoming with
       | [ neighbor1; neighbor2 ] ->
         Some (Trace (Coordinate.sub neighbor1 coord, Coordinate.sub neighbor2 coord))
       | _ ->
         (match incoming @ could_be_connected with
          | [ neighbor1; neighbor2 ] ->
            Some (Trace (Coordinate.sub neighbor1 coord, Coordinate.sub neighbor2 coord))
          | _ -> None)))
;;

let find_all_options_for_tiles (board : Tile.t Map.M(Coordinate).t) =
  Map.filter_mapi board ~f:(fun ~key:coord ~data:tile : Tile.t list option ->
    match tile with
    | Trace _ | Obstruction -> None
    | Damaged ->
      let incoming = incoming_neighbors board coord |> Set.to_list in
      let could_be_connected =
        Coordinate.neighbors coord
        |> Set.filter ~f:(fun neighbor_coord ->
          match Map.find board neighbor_coord with
          | Some Damaged -> true
          | None | Some (Obstruction | Trace _) -> false)
        |> Set.to_list
      in
      let make_trace neighbor1 neighbor2 : Tile.t =
        Trace (Coordinate.sub neighbor1 coord, Coordinate.sub neighbor2 coord)
      in
      (match incoming with
       | [ neighbor1; neighbor2 ] -> Some [ make_trace neighbor1 neighbor2 ]
       | [ definite_neighbor ] ->
         (match List.is_empty could_be_connected with
          | true -> None
          | false -> Some (List.map could_be_connected ~f:(make_trace definite_neighbor)))
       | [] ->
         (match List.length could_be_connected >= 2 with
          | false -> None
          | true ->
            List.cartesian_product could_be_connected could_be_connected
            |> List.filter ~f:(fun (c1, c2) -> not ([%equal: Coordinate.t] c1 c2))
            |> List.map ~f:(fun (c1, c2) -> make_trace c1 c2)
            |> Some)
       | _ -> failwith "too many incoming neighbors"))
;;

let rec fill_tiles board =
  let replacements = find_tiles_that_can_be_filled board in
  match Map.is_empty replacements with
  | true -> board
  | false ->
    fill_tiles
      (Map.merge board replacements ~f:(fun ~key:_ tiles ->
         match tiles with
         | `Left tile | `Right tile | `Both (_, tile) -> Some tile))
;;

let board_can't_be_solved (board : Tile.t Map.M(Coordinate).t) =
  let has_impossible_tile =
    Map.existsi board ~f:(fun ~key:coord ~data:tile ->
      match tile with
      | Trace _ | Obstruction -> false
      | Damaged ->
        let incoming = incoming_neighbors board coord in
        let could_be_connected =
          Coordinate.neighbors coord
          |> Set.filter ~f:(fun neighbor_coord ->
            match Map.find board neighbor_coord with
            | Some Damaged -> true
            | None | Some (Obstruction | Trace _) -> false)
        in
        Set.length incoming + Set.length could_be_connected < 2 || Set.length incoming > 2)
  in
  match has_impossible_tile with
  | true -> true
  | false ->
    let num_that_should_be_in_loop =
      Map.count board ~f:(function
        | Trace _ | Damaged -> true
        | Obstruction -> false)
    in
    let loop_length = longest_loop board in
    Int.between loop_length ~low:1 ~high:(num_that_should_be_in_loop - 1)
;;

let fill_tiles2 board =
  let is_solved =
    Map.for_all ~f:(fun (tile : Tile.t) ->
      match tile with
      | Obstruction | Trace _ -> true
      | Damaged -> false)
  in
  let rec aux board =
    let definite_replacements = find_tiles_that_can_be_filled board in
    match Map.is_empty definite_replacements with
    | false ->
      fill_tiles
        (Map.merge board definite_replacements ~f:(fun ~key:_ tiles ->
           match tiles with
           | `Left tile | `Right tile | `Both (_, tile) -> Some tile))
      |> aux
    | true ->
      (match board_can't_be_solved board with
       | true -> None
       | false ->
         (match is_solved board with
          | true -> Some board
          | false ->
            let coord, options =
              find_all_options_for_tiles board
              |> Map.to_alist
              |> List.min_elt
                   ~compare:
                     (Comparable.lift [%compare: int] ~f:(fun (_coord, tiles) ->
                        List.length tiles))
              |> Option.value_exn
            in
            List.find_map options ~f:(fun tile ->
              aux (Map.set board ~key:coord ~data:tile))))
  in
  aux board |> Option.value_exn
;;

let print_time board =
  let position_factor coord = 1 + Coordinate.y coord + (1000 * Coordinate.x coord) in
  Map.sumi
    (module Int)
    board
    ~f:(fun ~key:coord ~data:tile -> position_factor coord * Tile.print_time tile)
;;

let part1 s = parse s |> fill_tiles |> print_time |> Int.to_string

let part2 s =
  parse s |> fill_tiles2 |> show_board;
  parse s |> fill_tiles2 |> print_time |> Int.to_string
;;
