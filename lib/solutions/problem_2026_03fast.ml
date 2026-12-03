open! Core

let max_row_length = 141
let buf = Array.create ~len:(max_row_length * max_row_length * 2) 0
let ptr = ref 0

let push num =
  buf.(!ptr) <- num;
  incr ptr
;;

let push_coord x y =
  push x;
  push y
;;

let reset () = ptr := 0

let unchecked_board_get s ~x ~y ~side_length =
  let i = (y * (side_length + 1)) + x in
  [%equal: char] '#' (String.get s i)
;;

let board_get s ~x ~y ~side_length =
  match
    Int.between x ~low:0 ~high:(side_length - 1)
    && Int.between y ~low:0 ~high:(side_length - 1)
  with
  | true -> unchecked_board_get s ~x ~y ~side_length
  | false -> false
;;

let part1 s =
  let side_length = String.index_exn s '\n' in
  let res = ref 0 in
  for y = 0 to side_length - 2 do
    reset ();
    for x = 0 to side_length - 1 do
      match unchecked_board_get s ~x ~y ~side_length with
      | false -> ()
      | true ->
        let i = ref (!ptr - 1) in
        while !i >= 0 do
          let x2 = buf.(!i) in
          decr i;
          let l = x - x2 in
          match y + l >= side_length with
          | true -> i := -1
          | false ->
            res
            := !res
               + Bool.to_int
                   (unchecked_board_get s ~x ~y:(y + l) ~side_length
                    && unchecked_board_get s ~x:x2 ~y:(y + l) ~side_length)
        done;
        if unchecked_board_get s ~x ~y ~side_length then push x
    done
  done;
  Int.to_string !res
;;

let part2 s =
  reset ();
  let side_length = String.index_exn s '\n' in
  let res = ref 0 in
  for y = 0 to side_length - 1 do
    for x = 0 to side_length - 1 do
      match unchecked_board_get s ~x ~y ~side_length with
      | false -> ()
      | true ->
        for i = 0 to (!ptr - 1) / 2 do
          let x2, y2 = buf.(i * 2), buf.((i * 2) + 1) in
          match x > x2 && y >= y2 with
          | false -> ()
          | true ->
            let dx, dy = x - x2, y - y2 in
            res
            := !res
               + Bool.to_int
                   (board_get s ~x:(x - dy) ~y:(y + dx) ~side_length
                    && board_get s ~x:(x2 - dy) ~y:(y2 + dx) ~side_length)
        done;
        push_coord x y
    done
  done;
  Int.to_string !res
;;
