open! Core

module T = struct
  type t = int * int [@@deriving compare, equal, sexp]
end

include Comparable.Make (T)
include T

let make ~x ~y = x, y
let of_xy (x, y) = make ~x ~y
let x (x, _y) = x
let y (_x, y) = y
let xy t = t
let n = 0, 1
let s = 0, -1
let e = 1, 0
let w = -1, 0
let add (x1, y1) (x2, y2) = x1 + x2, y1 + y2
let sub (x1, y1) (x2, y2) = x1 - x2, y1 - y2
let neighbors t = Set.of_list [ add t n; add t s; add t e; add t w ]
