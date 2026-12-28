(* When a course is given: a predicate on semesters that can answer "don't know". *)
open Sem

type ternary = Yes | No | Unsure
type t = Sem.t -> ternary

let of_bool b = if b then Yes else No

let ( &&& ) p q t =
  match (p t, q t) with
  | No, _ | _, No -> No
  | Yes, Yes -> Yes
  | _ -> Unsure

let ( ||| ) p q t =
  match (p t, q t) with
  | Yes, _ | _, Yes -> Yes
  | No, No -> No
  | _ -> Unsure

let autumn : t = fun t -> of_bool (t.season = Autumn)
let spring : t = fun t -> of_bool (t.season = Spring)
let any : t = autumn ||| spring
let odd_years : t = fun t -> of_bool (t.year mod 2 = 1)
let even_years : t = fun t -> of_bool (t.year mod 2 = 0)
let alt_years : t = fun _ -> Unsure (* every other year, which ones unknown *)
