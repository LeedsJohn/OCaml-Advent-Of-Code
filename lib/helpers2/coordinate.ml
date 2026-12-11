open! Core

module T = struct
  type t = int * int [@@deriving compare, equal, sexp]
end

include Comparator.Make (T)
include T

let make ~x ~y = x, y
let of_xy (x, y) = make ~x ~y
let x (x, _y) = x
let y (_x, y) = y
let xy t = t
