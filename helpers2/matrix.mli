open! Core

(* CR: this api is garbage and i should either just inline this into the problem where i
   used it or come up with a better version. *)
type t

val of_map : float Map.M(Coordinate).t -> t
val to_map : t -> float Map.M(Coordinate).t
val rref : t -> num_rows:int -> num_cols:int -> t
