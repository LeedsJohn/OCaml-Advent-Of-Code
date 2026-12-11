open! Core
open Helpers2

module Position = struct
  type t =
    | At of Coordinate.t
    | Between of string * string
    | Dif of
        { id : string
        ; dif : Coordinate.t
        }
end

let solve s ~goal =
  let parse_line line : _ * Position.t =
    let get_coords () =
      match Helpers.Parse.line_numbers line with
      | [ x; y ] -> Coordinate.make ~x ~y
      | _ -> failwith "not two numbers in line"
    in
    match String.split line ~on:' ' with
    | [ id; "is"; "at"; _coords ] -> id, At (get_coords ())
    | [ id; "is"; _coords; "from"; id2 ] -> id, Dif { id = id2; dif = get_coords () }
    | [ id; "is"; "between"; id2; "and"; id3 ] -> id, Between (id2, id3)
    | _ -> failwith "malformed line"
  in
  let positions = String.split_lines s |> List.map ~f:parse_line in
  let id_to_col_map =
    List.map positions ~f:(fun (id, pos) ->
      let pos_ids =
        match pos with
        | At _ -> []
        | Between (id1, id2) -> [ id1; id2 ]
        | Dif { id; dif = _ } -> [ id ]
      in
      id :: pos_ids)
    |> List.join
    |> List.dedup_and_sort ~compare:[%compare: string]
    |> List.mapi ~f:(fun i s -> s, i)
    |> Map.of_alist_exn (module String)
  in
  let id_to_col = Map.find_exn id_to_col_map in
  let num_ids = Map.length id_to_col_map in
  let x_col = num_ids in
  let y_col = num_ids + 1 in
  let matrix =
    List.foldi
      positions
      ~init:(Map.empty (module Coordinate))
      ~f:(fun row acc (id, pos) ->
        (id_to_col id, 1.)
        ::
        (match pos with
         | At coord ->
           let x, y = Coordinate.xy coord in
           [ x_col, Float.of_int x; y_col, Float.of_int y ]
         | Between (id1, id2) -> [ id_to_col id1, -0.5; id_to_col id2, -0.5 ]
         | Dif { id; dif } ->
           let x, y = Coordinate.xy dif in
           [ id_to_col id, -1.; x_col, Float.of_int x; y_col, Float.of_int y ])
        |> List.fold ~init:acc ~f:(fun acc (col, val_) ->
          Map.add_exn acc ~key:(Coordinate.make ~x:col ~y:row) ~data:val_))
    |> Matrix.of_map
  in
  let matrix =
    Matrix.rref matrix ~num_rows:num_ids ~num_cols:(num_ids + 2) |> Matrix.to_map
  in
  let goal_row =
    List.range 0 num_ids
    |> List.find_exn ~f:(fun row ->
      [%equal: int list]
        (List.range 0 num_ids
         |> List.filter ~f:(fun col -> Map.mem matrix (Coordinate.make ~x:col ~y:row)))
        [ id_to_col goal ])
  in
  let x = Map.find_exn matrix (Coordinate.make ~x:x_col ~y:goal_row) |> Float.to_int in
  let y = Map.find_exn matrix (Coordinate.make ~x:y_col ~y:goal_row) |> Float.to_int in
  [%string "%{x#Int},%{y#Int}"]
;;

let part1 = solve ~goal:"SHOVEL"
let part2 = solve ~goal:"X"
