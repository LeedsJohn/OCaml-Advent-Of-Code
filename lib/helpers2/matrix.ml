open! Core

type t = float Map.M(Coordinate).t

let erase_zeros = Map.filter ~f:(fun x -> Float.( > ) (Float.abs x) 0.0000001)

let rref t ~num_rows ~num_cols =
  let t = erase_zeros t in
  let multiply t ~row ~val_ =
    Map.mapi t ~f:(fun ~key:coord ~data:n ->
      match Coordinate.y coord = row with
      | true -> n *. val_
      | false -> n)
    |> erase_zeros
  in
  let swap t ~row1 ~row2 =
    Map.map_keys_exn
      (module Coordinate)
      t
      ~f:(fun coord ->
        let x, y = Coordinate.xy coord in
        match y = row1 with
        | true -> Coordinate.make ~x ~y:row2
        | false ->
          (match y = row2 with
           | true -> Coordinate.make ~x ~y:row1
           | false -> coord))
  in
  let add t ~to_ ~from ~from_mult =
    Map.keys t
    |> List.filter ~f:(fun coord -> Coordinate.y coord = from)
    |> List.fold ~init:t ~f:(fun acc from_coord ->
      let x = Coordinate.x from_coord in
      Map.update acc (Coordinate.make ~x ~y:to_) ~f:(function
        | None -> from_mult *. Map.find_exn t from_coord
        | Some n -> n +. (from_mult *. Map.find_exn t from_coord)))
    |> erase_zeros
  in
  let row_to_swap t ~start_row =
    let row_with_non_zero_in_col col =
      Map.keys t
      |> List.find_map ~f:(fun coord ->
        let x, y = Coordinate.xy coord in
        Option.some_if (x = col && y >= start_row) y)
    in
    List.range start_row num_cols |> List.find_map ~f:row_with_non_zero_in_col
  in
  let leftmost_non_zero_col t ~row =
    List.range 0 num_cols |> List.find ~f:(fun x -> Map.mem t (Coordinate.make ~x ~y:row))
  in
  let scale_row_so_leftmost_non_zero_is_one t ~row =
    match leftmost_non_zero_col t ~row with
    | None -> t
    | Some leftmost_non_zero_col ->
      multiply
        t
        ~row
        ~val_:(1. /. Map.find_exn t (Coordinate.make ~x:leftmost_non_zero_col ~y:row))
  in
  let eliminate_pivots t ~pivot_row ~elimination_rows =
    match leftmost_non_zero_col t ~row:pivot_row with
    | None -> t
    | Some pivot_col ->
      List.fold elimination_rows ~init:t ~f:(fun t row ->
        match Map.find t (Coordinate.make ~x:pivot_col ~y:row) with
        | None -> t
        | Some val_ -> add t ~to_:row ~from:pivot_row ~from_mult:(-.val_))
  in
  let t =
    List.range 0 num_rows
    |> List.fold ~init:t ~f:(fun t row ->
      let swap_row = row_to_swap t ~start_row:row in
      match swap_row with
      | None -> t
      | Some swap_row ->
        let t =
          swap t ~row1:row ~row2:swap_row |> scale_row_so_leftmost_non_zero_is_one ~row
        in
        eliminate_pivots
          t
          ~pivot_row:row
          ~elimination_rows:(List.range (row + 1) num_rows))
  in
  List.range ~stride:(-1) (num_rows - 1) 0
  |> List.fold ~init:t ~f:(fun t row ->
    eliminate_pivots t ~pivot_row:row ~elimination_rows:(List.range 0 row))
;;

let of_map = erase_zeros
let to_map t = t
