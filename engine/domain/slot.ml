(* A course's weekly meeting, from the course book's reference week. *)

type day = Mon | Tue | Wed | Thu | Fri
type kind = Lecture | Exercises | Lab

type t = { day : day; start : int; stop : int; kind : kind }
(** hours; stop is exclusive *)

let days = [ Mon; Tue; Wed; Thu; Fri ]

let day_name = function
  | Mon -> "Mon"
  | Tue -> "Tue"
  | Wed -> "Wed"
  | Thu -> "Thu"
  | Fri -> "Fri"

let covers s d h = s.day = d && s.start <= h && h < s.stop
