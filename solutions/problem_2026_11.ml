open! Core
open Helpers

let little = Int.min_value / 2
let big = Int.max_value / 2

module Instruction_type = struct
  type t =
    | Add_to of int
    | Subtract of int
end

module Range : sig
  type t = private
    | Empty
    | Range of
        { low : int
        ; high : int
        }
  [@@deriving sexp]

  val all : t
  val length : t -> int
  val make : int -> int -> t
  val intersection : t -> t -> t
  val invert : t -> t list
  val union_list : t list -> t list
end = struct
  type t =
    | Empty
    | Range of
        { low : int
        ; high : int
        }
  [@@deriving sexp]

  let make n1 n2 = Range { low = Int.min n1 n2; high = Int.max n1 n2 }

  let length = function
    | Empty -> 0
    | Range { low; high } -> high - low + 1
  ;;

  let invert = function
    | Empty -> [ make big little ]
    | Range { low; high } -> [ make little (low - 1); make (high + 1) big ]
  ;;

  let all = make little big

  let rec intersection t1 t2 =
    match t1, t2 with
    | Empty, Empty | Empty, Range _ | Range _, Empty -> Empty
    | Range { low = l1; high = h1 }, Range { low = l2; high = h2 } ->
      (match l1 <= l2 with
       | false -> intersection t2 t1
       | true ->
         (match h1 >= l2 with
          | false -> Empty
          | true -> make l2 (Int.min h1 h2)))
  ;;

  let union_list ts =
    List.filter_map ts ~f:(function
      | Empty -> None
      | Range { low; high } -> Some (low, high))
    |> List.sort ~compare:[%compare: int * int]
    |> List.fold ~init:[] ~f:(fun acc (low, high) ->
      match acc with
      | [] -> [ low, high ]
      | (prev_low, prev_high) :: tl ->
        (match low - 1 <= prev_high with
         | true -> (prev_low, Int.max high prev_high) :: tl
         | false -> (low, high) :: acc))
    |> List.map ~f:(fun (n1, n2) -> make n1 n2)
  ;;
end

module Condition = struct
  type t =
    | Less_than of int
    | Greater_than of int

  let check t x =
    match t with
    | Less_than y -> x < y
    | Greater_than y -> x > y
  ;;

  let true_range = function
    | Less_than x -> Range.make little (x - 1)
    | Greater_than x -> Range.make big (x + 1)
  ;;
end

module Instruction = struct
  type t =
    { instruction_type : Instruction_type.t
    ; condition : Condition.t option
    }

  let parse line =
    let nums = Parse.line_numbers line in
    let condition : Condition.t option =
      match String.mem line '<' with
      | true -> Some (Less_than (List.last_exn nums))
      | false ->
        (match String.mem line '>' with
         | true -> Some (Greater_than (List.last_exn nums))
         | false -> None)
    in
    let instruction_type : Instruction_type.t =
      match String.is_substring line ~substring:"acc = acc + " with
      | true -> Add_to (List.hd_exn nums)
      | false -> Subtract (List.hd_exn nums)
    in
    { condition; instruction_type }
  ;;

  let run { instruction_type; condition } acc =
    let passes_condition =
      match condition with
      | None -> true
      | Some condition -> Condition.check condition acc
    in
    let new_acc =
      match instruction_type with
      | Add_to x -> acc + x
      | Subtract x -> x - acc
    in
    match passes_condition with
    | false -> acc
    | true -> new_acc
  ;;

  let accs_that_lead_to_goal { instruction_type; condition } ~low ~high =
    let if_instruction_runs =
      match instruction_type with
      | Add_to x -> Range.make (low - x) (high - x)
      | Subtract x -> Range.make ((low * -1) + x) ((high * -1) + x)
    in
    let condition_runs_range =
      match condition with
      | None -> Range.all
      | Some condition -> Condition.true_range condition
    in
    Range.union_list
      (Range.intersection condition_runs_range if_instruction_runs
       :: (Range.invert condition_runs_range
           |> List.map ~f:(Range.intersection (Range.make low high))))
  ;;
end

let get_program s = String.split_lines s |> List.map ~f:Instruction.parse
let run_program = List.fold ~f:(Fn.flip Instruction.run)
let part1 s = get_program s |> run_program ~init:2026 |> Int.to_string

let part2 s =
  get_program s
  |> List.rev
  |> List.fold
       ~init:[ Range.make 2026 2026 ]
       ~f:(fun ranges line ->
         List.filter_map ranges ~f:(function
           | Empty -> None
           | Range { low; high } ->
             Some (Instruction.accs_that_lead_to_goal line ~low ~high))
         |> List.join
         |> Range.union_list)
  |> List.sum (module Int) ~f:Range.length
  |> Int.to_string
;;

let%expect_test "" =
  let res =
    Instruction.accs_that_lead_to_goal
      { instruction_type = Add_to 1; condition = Some (Less_than 2) }
      ~low:2
      ~high:2
  in
  print_s [%message (res : Range.t list)];
  [%expect {| (res ((Range (low 1) (high 2)))) |}]
;;
