open! Core

type t = private int * int [@@deriving compare, equal, sexp]

include Comparator.S with type t := t

val make : x:int -> y:int -> t
val of_xy : int * int -> t
val x : t -> int
val y : t -> int
val xy : t -> int * int
