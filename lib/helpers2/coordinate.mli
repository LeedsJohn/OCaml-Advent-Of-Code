open! Core

type t = private int * int [@@deriving compare, equal, sexp]

include Comparator.S with type t := t

val make : x:int -> y:int -> t
val of_xy : int * int -> t
val x : t -> int
val y : t -> int
val xy : t -> int * int

(** north (0, 1) *)
val n : t

(** south (0, -1) *)
val s : t

(** east (1, 0) *)
val e : t

(** west (-1, 0) *)
val w : t

val add : t -> t -> t
val sub : t -> t -> t
val neighbors : t -> (t, comparator_witness) Set.t
