open! Core

module Rule = struct
  type t =
    | Press of int
    | Mult of int
    | Div of int
    | Convert of
        { from : int
        ; to_ : int
        }
    | Oct
    | Bksp
  [@@deriving sexp_of]
end

let apply_rule n : Rule.t -> int = function
  | Press d -> (n * 10) + d
  | Mult d -> n * d
  | Div d -> n / d
  | Convert { from; to_ } ->
    Int.to_string n
    |> String.substr_replace_all ~pattern:(Int.to_string from) ~with_:(Int.to_string to_)
    |> Int.of_string
  | Oct -> Printf.sprintf "%o" n |> Int.of_string
  | Bksp -> n / 10
;;

let apply_rule2 n rule =
  let res = apply_rule n rule in
  match res >= 10000 with
  | false -> res
  | true -> n
;;

let parse_rules s =
  let res = [] in
  let res =
    match String.is_substring s ~substring:"oct" with
    | true -> (Oct : Rule.t) :: res
    | false -> res
  in
  let res =
    match String.is_substring s ~substring:"bksp" with
    | true -> (Bksp : Rule.t) :: res
    | false -> res
  in
  let i_to_int i = String.get s i |> Char.get_digit_exn in
  String.foldi s ~init:res ~f:(fun i acc c ->
    match c with
    | '*' -> Mult (i_to_int (i + 1)) :: acc
    | '/' -> Div (i_to_int (i + 1)) :: acc
    | '-' -> Convert { from = i_to_int (i - 1); to_ = i_to_int (i + 2) } :: acc
    | '[' ->
      (match String.get s (i + 2) with
       | ']' -> Press (i_to_int (i + 1)) :: acc
       | _ -> acc)
    | _ -> acc)
;;

let part1 s =
  let rules = parse_rules s in
  let rec aux res steps =
    match steps with
    | 0 -> res
    | _ ->
      let next =
        Set.to_list res
        |> List.map ~f:(fun n -> List.map rules ~f:(apply_rule n))
        |> List.join
        |> Set.of_list (module Int)
      in
      aux next (steps - 1) |> Set.union res
  in
  aux (Set.singleton (module Int) 0) 3 |> Set.sum (module Int) ~f:Fn.id |> Int.to_string
;;

let part2 s =
  let rules = parse_rules s in
  let rec aux ~tried ~to_try =
    match Set.choose to_try with
    | None -> tried
    | Some n ->
      let tried = Set.add tried n in
      let to_try = Set.remove to_try n in
      let new_to_try =
        List.map rules ~f:(apply_rule2 n)
        |> List.filter ~f:(fun n -> not (Set.mem tried n))
        |> Set.of_list (module Int)
      in
      let to_try = Set.union to_try new_to_try in
      aux ~tried ~to_try
  in
  aux ~tried:(Set.empty (module Int)) ~to_try:(Set.singleton (module Int) 0)
  |> Set.sum (module Int) ~f:Fn.id
  |> Int.to_string
;;
