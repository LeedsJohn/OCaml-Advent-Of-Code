open! Core
open Helpers

let char_at_pos seed pos =
  let seed_length = String.length seed in
  let num_chars_after_iteration i = seed_length + (i * (i + 1) / 2) in
  let num_iters_for_pos_to_exist pos =
    let rec bsearch ~l ~r =
      let m = (l + r) / 2 in
      match l >= r with
      | true -> m
      | false ->
        (match num_chars_after_iteration m > pos with
         | false -> bsearch ~l:(m + 1) ~r
         | true -> bsearch ~l ~r:m)
    in
    bsearch ~l:0 ~r:100000000
  in
  let rec aux pos =
    match pos < seed_length with
    | true -> String.get seed pos
    | false ->
      let i = num_iters_for_pos_to_exist pos in
      let offset = pos - num_chars_after_iteration (i - 1) in
      aux ((i * 2) - 2 - offset)
  in
  aux pos
;;

let parse s =
  match String.split_lines s with
  | [ a; b; c ] ->
    ( String.chop_prefix_exn a ~prefix:"Seed: "
    , Parse.line_numbers b |> List.hd_exn
    , Parse.line_numbers c |> List.hd_exn )
  | _ -> failwith "bad number of lines"
;;

let solve ~seed ~start ~length =
  List.range (start - 1) (start - 1 + length)
  |> List.map ~f:(char_at_pos seed)
  |> String.of_list
;;

let part1 s =
  let seed, start, length = parse s in
  solve ~seed ~start ~length
;;

let part2 s =
  let seed, start, length = parse s in
  solve ~seed ~start:(start + 100000000000000) ~length
;;
