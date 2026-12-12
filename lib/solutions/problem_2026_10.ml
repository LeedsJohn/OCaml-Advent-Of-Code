open! Core
open Helpers

module Board : sig
  type t

  val parse : string -> t
  val neighbors : t -> Coordinate.t -> Set.M(Coordinate).t
  val robot_starts : t -> Set.M(Coordinate).t
  val shelters : t -> Set.M(Coordinate).t
  val interesting_paths_from : t -> Coordinate.t -> Coordinate.t list list
  val djikstra : t -> Coordinate.t -> int Map.M(Coordinate).t
  val all_coords : t -> Set.M(Coordinate).t
end = struct
  type t = string array

  let parse s = String.split_lines s |> Array.of_list

  let get t coord =
    let x, y = Coordinate.xy coord in
    String.get t.(y) x
  ;;

  let all_coords t =
    List.cartesian_product
      (List.range 0 (String.length t.(0)))
      (List.range 0 (Array.length t))
    |> List.map ~f:(fun (x, y) -> Coordinate.make ~x ~y)
    |> List.filter ~f:(fun coord -> not ([%equal: char] '#' (get t coord)))
    |> Set.of_list (module Coordinate)
  ;;

  let filter_coords t ~f = all_coords t |> Set.filter ~f:(fun coord -> f (get t coord))
  let shelters t = filter_coords t ~f:([%equal: char] 'S')
  let robot_starts t = filter_coords t ~f:([%equal: char] '@')

  let neighbors t coord =
    Coordinate.neighbors coord
    |> List.filter ~f:(fun neighbor ->
      let x, y = Coordinate.xy neighbor in
      Int.between x ~low:0 ~high:(String.length t.(0) - 1)
      && Int.between y ~low:0 ~high:(Array.length t - 1)
      && String.mem ".S@" (get t neighbor))
    |> Set.of_list (module Coordinate)
  ;;

  let interesting_paths_from t coord =
    let rec follow_path path =
      let cur = List.hd_exn path in
      match get t cur with
      | '@' -> List.rev path
      | _ ->
        (match neighbors t cur |> Set.to_list with
         | [] -> failwith "impossible"
         | [ _ ] -> []
         | _ :: _ :: _ :: _ -> List.rev path
         | [ n1; n2 ] ->
           follow_path
             ((match [%equal: Coordinate.t] n1 (List.nth_exn path 1) with
               | true -> n2
               | false -> n1)
              :: path))
    in
    neighbors t coord
    |> Set.to_list
    |> List.map ~f:(fun neighbor -> follow_path [ neighbor; coord ])
    |> List.filter ~f:(Fn.non List.is_empty)
  ;;

  let djikstra t start_pos =
    let module Coord_and_dist = struct
      type t =
        { dist : int
        ; coord : Coordinate.t
        }
      [@@deriving fields ~getters, sexp]

      let compare =
        Comparable.lexicographic
          [ Comparable.lift [%compare: int] ~f:dist
          ; Comparable.lift [%compare: Coordinate.t] ~f:coord
          ]
      ;;
    end
    in
    let module Pq = Priority_queue.Make (Coord_and_dist) in
    let rec aux pq res =
      match Pq.get pq with
      | None -> res
      | Some ({ dist; coord }, pq) ->
        (match Map.add res ~key:coord ~data:dist with
         | `Duplicate -> aux pq res
         | `Ok res ->
           let pq =
             neighbors t coord
             |> Set.filter ~f:(fun neighbor -> not (Map.mem res neighbor))
             |> Set.fold ~init:pq ~f:(fun pq coord ->
               Pq.add pq { dist = dist + 1; coord })
           in
           aux pq res)
    in
    aux (Pq.singleton { dist = 0; coord = start_pos }) (Map.empty (module Coordinate))
  ;;
end

module Board_dists : sig
  type t

  val make : Board.t -> t
  val dist : t -> Coordinate.t -> Coordinate.t -> int option
end = struct
  module Coord_pair = struct
    module T = struct
      type t = Coordinate.t * Coordinate.t [@@deriving compare, sexp]
    end

    include Comparator.Make (T)
    include T

    let make c1 c2 =
      match [%compare: Coordinate.t] c1 c2 |> Ordering.of_int with
      | Less | Equal -> c1, c2
      | Greater -> c2, c1
    ;;
  end

  type t = int Map.M(Coord_pair).t

  let make board =
    Board.all_coords board
    |> Set.to_list
    |> List.map ~f:(fun start_pos ->
      Board.djikstra board start_pos
      |> Map.to_alist
      |> List.map ~f:(fun (end_pos, dist) -> Coord_pair.make start_pos end_pos, dist))
    |> List.join
    |> Map.of_alist_reduce (module Coord_pair) ~f:Fn.const
  ;;

  let dist t c1 c2 = Map.find t (Coord_pair.make c1 c2)
end

module State = struct
  module T = struct
    type t = Set.M(Coordinate).t [@@deriving compare, equal, sexp]
  end

  include Comparator.Make (T)
  include T
end

module State_and_stats = struct
  type t =
    { state : State.t
    ; g : int
    ; steps : int
    }
  [@@deriving fields ~getters, sexp]

  let compare =
    Comparable.lexicographic
      [ Comparable.lift [%compare: int] ~f:g
      ; Comparable.lift [%compare: int] ~f:steps
      ; Comparable.lift [%compare: State.t] ~f:state
      ]
  ;;
end

let g1 ~robots ~shelters ~board_dists =
  let rec aux cur ~robots ~shelters =
    match Set.choose robots with
    | None -> Some cur
    | Some robot ->
      Set.fold shelters ~init:None ~f:(fun acc shelter ->
        let dist = Board_dists.dist board_dists robot shelter in
        match dist with
        | None -> acc
        | Some dist ->
          (match
             ( aux
                 (cur + dist)
                 ~robots:(Set.remove robots robot)
                 ~shelters:(Set.remove shelters shelter)
             , acc )
           with
           | None, _ -> acc
           | (Some _ as x), None -> x
           | Some x, Some y -> Some (Int.min x y)))
  in
  aux 0 ~robots ~shelters |> Option.value ~default:Int.max_value
;;

let neighbors1 ({ state; steps; g = _ } : State_and_stats.t) ~board ~shelters ~board_dists
  =
  let where_can_robot_go robot =
    Board.interesting_paths_from board robot
    |> List.filter ~f:(fun path ->
      List.tl_exn path |> List.for_all ~f:(fun pos -> not (Set.mem state pos)))
    |> List.map ~f:(fun path -> List.last_exn path, List.length path - 1)
  in
  Set.to_list state
  |> List.map ~f:(fun robot ->
    where_can_robot_go robot
    |> List.map ~f:(fun (new_pos, steps_taken) : State_and_stats.t ->
      let state = Set.add (Set.remove state robot) new_pos in
      { state
      ; steps = steps + steps_taken
      ; g = steps + steps_taken + g1 ~robots:state ~shelters ~board_dists
      }))
  |> List.join
;;

let g2 ~robots ~shelters ~board_dists =
  Set.to_list robots
  |> List.map ~f:(fun robot ->
    Set.to_list shelters
    |> List.map ~f:(fun shelter ->
      Board_dists.dist board_dists robot shelter |> Option.value ~default:Int.max_value)
    |> List.min_elt ~compare:[%compare: int]
    |> Option.value_exn)
  |> List.max_elt ~compare:[%compare: int]
  |> Option.value_exn
;;

let neighbors2 ({ state; steps; g = _ } : State_and_stats.t) ~board ~shelters ~board_dists
  =
  let new_position ~robot ~dir =
    let new_pos = Coordinate.add robot dir in
    match Set.mem (Board.neighbors board robot) new_pos with
    | true -> new_pos
    | false -> robot
  in
  List.map Coordinate.offsets ~f:(fun dir ->
    Set.map (module Coordinate) state ~f:(fun robot -> new_position ~robot ~dir))
  |> List.filter ~f:(fun new_state -> Set.length new_state = Set.length state)
  |> List.filter ~f:(fun new_state -> not ([%equal: Set.M(Coordinate).t] new_state state))
  |> List.dedup_and_sort ~compare:[%compare: Set.M(Coordinate).t]
  |> List.map ~f:(fun state : State_and_stats.t ->
    { state; steps = steps + 1; g = steps + 1 + g2 ~robots:state ~shelters ~board_dists })
;;

let solve board ~neighbors =
  let board_dists = Board_dists.make board in
  let module Pq = Priority_queue.Make (State_and_stats) in
  let shelters = Board.shelters board in
  let rec aux pq seen =
    match Pq.get pq with
    | None -> failwith "no answer"
    | Some (({ state; steps; g = _ } as state_and_stats), pq) ->
      (match [%equal: State.t] state shelters with
       | true -> steps
       | false ->
         (match Set.mem seen state with
          | true -> aux pq seen
          | false ->
            let seen = Set.add seen state in
            let pq =
              neighbors state_and_stats ~board ~shelters ~board_dists
              |> List.filter ~f:(fun ({ state; steps = _; g = _ } : State_and_stats.t) ->
                not (Set.mem seen state))
              |> List.fold ~init:pq ~f:Pq.add
            in
            aux pq seen))
  in
  let start_robots = Board.robot_starts board in
  aux
    (Pq.singleton { state = start_robots; steps = 0; g = Int.max_value })
    (Set.empty (module State))
;;

let get_boards s =
  String.substr_replace_all s ~pattern:"\n\n" ~with_:"*"
  |> String.split ~on:'*'
  |> List.map ~f:Board.parse
;;

let part1 s =
  get_boards s
  |> List.map ~f:(solve ~neighbors:neighbors1)
  |> List.reduce_exn ~f:( * )
  |> Int.to_string
;;

let part2 s =
  get_boards s
  |> List.map ~f:(solve ~neighbors:neighbors2)
  |> List.reduce_exn ~f:( * )
  |> Int.to_string
;;
