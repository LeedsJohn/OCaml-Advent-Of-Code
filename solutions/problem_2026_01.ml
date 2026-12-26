open! Core

let solve s cmp =
  let nums =
    String.split_lines s
    |> List.map ~f:Int.of_string
    |> List.fold
         ~init:(Map.empty (module Int))
         ~f:(fun acc n ->
           Map.update acc n ~f:(function
             | None -> 1
             | Some n -> n + 1))
    |> Map.to_alist
    |> List.sort ~compare:(Comparable.lift cmp ~f:snd)
  in
  match nums with
  | (a, _) :: (b, _) :: (c, _) :: _ -> Int.to_string (a * b * c)
  | _ -> failwith "not three unique nums"
;;

let part1 s = solve s (Comparable.reverse [%compare: int])
let part2 s = solve s [%compare: int]
