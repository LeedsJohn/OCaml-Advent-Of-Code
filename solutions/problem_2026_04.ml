open! Core

let can_solve_in s n =
  let check_i i =
    let unique_chars =
      List.range ~stride:n i (String.length s)
      |> List.map ~f:(String.get s)
      |> Set.of_list (module Char)
    in
    Set.length unique_chars = 1
    || (Set.mem unique_chars '?' && Set.length unique_chars <= 2)
  in
  List.range 0 n |> List.for_all ~f:check_i
;;

let solve_line s = List.range 1 (String.length s + 1) |> List.find_exn ~f:(can_solve_in s)
let part1 s = String.split_lines s |> List.sum (module Int) ~f:solve_line |> Int.to_string

let part2 s =
  String.filter s ~f:(Fn.compose not ([%equal: char] '\n')) |> solve_line |> Int.to_string
;;
