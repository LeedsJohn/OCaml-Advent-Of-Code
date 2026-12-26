(* cringe problem that would have been better if it was specified that you can only step
   in and out of each tile one way. unless i'm missing something and it was possible to
   solve it without knowing that. *)
open! Core
open Helpers

module Room = struct
  type t =
    { recursive : char array array
    ; mundane : char array array
    }
end

module Side = struct
  type t =
    | L
    | R
    | U
    | D
  [@@deriving compare, equal, hash, sexp_of]

  let all = [ L; R; U; D ]

  let opposite = function
    | L -> R
    | R -> L
    | U -> D
    | D -> U
  ;;
end

module Distance = struct
  type t =
    | Unreachable
    | Steps of int
  [@@deriving compare, sexp_of]
end

module type Pos = sig
  type t [@@deriving compare, equal, sexp_of]

  include Comparator.S with type t := t
end

module Coord_and_side = struct
  module T = struct
    type t =
      { coord : Coordinate.t
      ; side : Side.t
      }
    [@@deriving compare, equal, sexp_of]
  end

  include Comparator.Make (T)
  include T
end

module Crossing = struct
  type t =
    { room_type : char
    ; recursive_steps : int
    ; from : Side.t
    ; to_ : Side.t
    }
  [@@deriving compare, hash, sexp_of]
end

let mundane_neighbors mundane coord =
  let length = Array.length mundane in
  Coordinate.neighbors coord
  |> List.filter ~f:(fun coord ->
    let x, y = Coordinate.xy coord in
    Int.between x ~low:0 ~high:(length - 1)
    && Int.between y ~low:0 ~high:(length - 1)
    && [%equal: char] mundane.(y).(x) '.')
  |> List.map ~f:(fun coord : (_ * Distance.t) -> coord, Steps 1)
  |> Map.of_alist_exn (module Coordinate)
;;

let dist
      (type a cmp)
      (module Pos : Pos with type t = a and type comparator_witness = cmp)
      ~(start_pos : a)
      ~(end_pos : a)
      ~(get_neighbors : a -> (a, _, cmp) Map.t)
  =
  let module Pos_and_steps = struct
    type t =
      { pos : Pos.t
      ; steps : int
      }
    [@@deriving fields ~getters, sexp_of]

    let compare =
      Comparable.lexicographic
        [ Comparable.lift [%compare: int] ~f:steps
        ; Comparable.lift [%compare: Pos.t] ~f:pos
        ]
    ;;
  end
  in
  let module Pq = Priority_queue.Make (Pos_and_steps) in
  let rec aux pq visited : Distance.t =
    match Pq.get pq with
    | None -> Unreachable
    | Some ({ pos; steps }, pq) ->
      (match Set.mem visited pos with
       | true -> aux pq visited
       | false ->
         (match [%equal: Pos.t] pos end_pos with
          | true -> Steps steps
          | false ->
            let visited = Set.add visited pos in
            let pq =
              get_neighbors pos
              |> Map.fold
                   ~init:pq
                   ~f:(fun ~key:next_pos ~data:(distance : Distance.t) pq ->
                     match distance with
                     | Unreachable -> pq
                     | Steps new_steps ->
                       Pq.add pq { pos = next_pos; steps = steps + new_steps })
            in
            aux pq visited))
  in
  aux (Pq.singleton { pos = start_pos; steps = 0 }) (Set.empty (module Pos))
;;

let side_to_coord (side : Side.t) ~length =
  match side with
  | L -> Coordinate.make ~x:0 ~y:(length / 2)
  | R -> Coordinate.make ~x:(length - 1) ~y:(length / 2)
  | U -> Coordinate.make ~x:(length / 2) ~y:0
  | D -> Coordinate.make ~x:(length / 2) ~y:(length - 1)
;;

let step_out coord (side : Side.t) =
  let x, y = Coordinate.xy coord in
  match side with
  | L -> Coordinate.make ~x:(x - 1) ~y
  | R -> Coordinate.make ~x:(x + 1) ~y
  | U -> Coordinate.make ~x ~y:(y - 1)
  | D -> Coordinate.make ~x ~y:(y + 1)
;;

let cache = Hashtbl.create (module Crossing)

let rec cross rooms ~room_type ~recursive_steps ~from ~to_ =
  Hashtbl.find_or_add cache { room_type; recursive_steps; from; to_ } ~default:(fun () ->
    let ({ recursive; mundane } : Room.t) = Map.find_exn rooms room_type in
    let length = Array.length mundane in
    let side_to_coord coord = side_to_coord coord ~length in
    match recursive_steps = 0 with
    | true ->
      dist
        (module Coordinate)
        ~start_pos:(side_to_coord from)
        ~end_pos:(side_to_coord to_)
        ~get_neighbors:(mundane_neighbors mundane)
    | false ->
      dist
        (module Coord_and_side)
        ~start_pos:{ coord = side_to_coord from; side = from }
        ~end_pos:{ coord = side_to_coord to_; side = to_ }
        ~get_neighbors:(recursive_neighbors rooms ~recursive ~recursive_steps))

and recursive_neighbors rooms { coord; side } ~recursive ~recursive_steps =
  let length = Array.length recursive in
  let x, y = Coordinate.xy coord in
  let in_bounds coord =
    let x, y = Coordinate.xy coord in
    Int.between x ~low:0 ~high:(length - 1) && Int.between y ~low:0 ~high:(length - 1)
  in
  let through_the_door : (Coord_and_side.t * Distance.t) list =
    let next = step_out coord side in
    match in_bounds next with
    | false -> []
    | true -> [ { coord = next; side = Side.opposite side }, Steps 1 ]
  in
  let across_the_tile =
    List.filter Side.all ~f:(fun to_ -> not ([%equal: Side.t] side to_))
    |> List.map ~f:(fun to_ : (Coord_and_side.t * _) ->
      ( { coord; side = to_ }
      , cross
          rooms
          ~room_type:recursive.(y).(x)
          ~recursive_steps:(recursive_steps - 1)
          ~from:side
          ~to_ ))
  in
  Map.of_alist_exn (module Coord_and_side) (through_the_door @ across_the_tile)
;;

let solve rooms ~recursive_steps =
  match cross rooms ~room_type:'T' ~recursive_steps ~from:L ~to_:R with
  | Steps n -> n
  | Unreachable -> failwith "unreachable end goal"
;;

let parse s =
  let lines = String.split_lines s |> Array.of_list in
  let length = String.length lines.(2) in
  let make_room start_line : _ * Room.t =
    let room_name =
      let i = String.index_exn lines.(start_line) '"' in
      String.get lines.(start_line) (i + 1)
    in
    let make_room pos =
      Array.sub lines ~pos ~len:length |> Array.map ~f:String.to_array
    in
    let recursive = make_room (start_line + 2) in
    let mundane = make_room (start_line + length + 3) in
    room_name, { recursive; mundane }
  in
  List.range ~stride:((2 * length) + 5) 0 (Array.length lines)
  |> List.map ~f:make_room
  |> Map.of_alist_exn (module Char)
;;

let part1 s =
  let rooms = parse s in
  solve rooms ~recursive_steps:9 |> Int.to_string
;;

let part2 _ = raise_s [%message "unimplemented"]
