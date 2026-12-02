open! Core

let d ~from ~to_ =
  let ctn = function
    | 'r' -> 0
    | 'o' -> 1
    | 'y' -> 2
    | 'g' -> 3
    | 'b' -> 4
    | 'v' -> 5
    | _ -> failwith "bad char"
  in
  let f = ctn from in
  let t = ctn to_ in
  match f < t with
  | true -> t - f
  | false -> 6 - (f - t)
;;

let solve s =
  let s = "r" ^ s in
  let rec aux i acc =
    match i + 1 >= String.length s with
    | true -> acc
    | false -> aux (i + 1) (acc + d ~from:(String.get s i) ~to_:(String.get s (i + 1)))
  in
  aux 0 0
;;

let part1 = Fn.compose Int.to_string solve

let part2 s =
  (* lazy dumb coding, i probably should just figure out the worst order by hand. and
       just calculate the distance. *)
  let counts =
    String.fold
      s
      ~init:(Map.empty (module Char))
      ~f:
        (Map.update ~f:(function
           | None -> 1
           | Some n -> n + 1))
  in
  let rec all_orders (remaining : char list) : char list list =
    match List.is_empty remaining with
    | true -> [ [] ]
    | false ->
      List.map remaining ~f:(fun c ->
        let other_chars = List.filter remaining ~f:(fun x -> not ([%equal: char] x c)) in
        all_orders other_chars |> List.map ~f:(List.cons c))
      |> List.join
  in
  let make_s order =
    List.map order ~f:(fun c ->
      let n = Map.find counts c |> Option.value ~default:0 in
      String.make n c)
    |> String.concat
  in
  all_orders (String.to_list "roygbv")
  |> List.map ~f:make_s
  |> List.map ~f:solve
  |> List.max_elt ~compare:[%compare: int]
  |> Option.value_exn
  |> Int.to_string
;;
