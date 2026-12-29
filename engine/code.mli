(** A course code. Abstract: the only way to make one is [of_string], which rejects
    malformed codes, so every [Code.t] in the program is well-formed. *)

type t = private string

val of_string : string -> (t, string) result
val to_string : t -> string
val compare : t -> t -> int
val equal : t -> t -> bool

val is_epfl : t -> bool
(** An EPFL code like CS-302 or MATH-203d, as opposed to a plan-local one like THESIS. *)

module Map : Map.S with type key = t
module Set : Set.S with type elt = t
