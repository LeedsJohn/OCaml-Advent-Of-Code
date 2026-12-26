open! Core

let to_board s =
  String.split_lines s
  |> Array.of_list_map ~f:(fun line ->
    String.to_array line |> Array.map ~f:([%equal: char] '#'))
;;

let iter_board_coords board ~start_x ~start_y ~f =
  for y = start_y to Array.length board - 1 do
    for x = start_x to Array.length board.(0) - 1 do
      f ~x ~y
    done
  done
;;

let part1 s =
  let board = to_board s in
  let max_x = Array.length board.(0) in
  let max_y = Array.length board in
  let res = ref 0 in
  for y = 0 to max_y - 1 do
    for x = 0 to max_x - 2 do
      match board.(y).(x) with
      | false -> ()
      | true ->
        for x2 = x + 1 to max_x - 1 do
          let d = x2 - x in
          res
          := !res
             + Bool.to_int
                 (y + d < max_y
                  && board.(y).(x2)
                  && board.(y + d).(x)
                  && board.(y + d).(x2))
        done
    done
  done;
  Int.to_string !res
;;

let part2 s =
  let board = to_board s in
  let res = ref 0 in
  let check ~x ~y =
    Int.between x ~low:0 ~high:(Array.length board.(0) - 1)
    && Int.between y ~low:0 ~high:(Array.length board - 1)
    && board.(y).(x)
  in
  iter_board_coords board ~start_x:0 ~start_y:0 ~f:(fun ~x ~y ->
    match board.(y).(x) with
    | false -> ()
    | true ->
      let start_x, start_y =
        match x + 1 = Array.length board.(0) with
        | true -> 0, y + 1
        | false -> x + 1, y
      in
      iter_board_coords board ~start_x ~start_y ~f:(fun ~x:x2 ~y:y2 ->
        let dx, dy = x2 - x, y2 - y in
        res
        := !res
           + Bool.to_int
               (x2 > x
                && board.(y2).(x2)
                && check ~x:(x2 - dy) ~y:(y2 + dx)
                && check ~x:(x - dy) ~y:(y + dx))));
  Int.to_string !res
;;
