(* When a course is given, as data, and its meaning as a function: eval : t -> Sem.t -> ternary. *)

type ternary = Yes | No | Unsure

type years =
  | Every  (** every year *)
  | Biennial of int option  (** every other year; Some y: given in academic year y *)
  | Not_given_in of int list  (** skipped in these academic years, otherwise unknown *)

type t = { seasons : Sem.season list; years : years; not_before : Sem.t option }

let any = { seasons = [ Autumn; Spring ]; years = Every; not_before = None }

let eval o (t : Sem.t) =
  let year = Sem.academic_year t in
  if not (List.mem t.season o.seasons) then No
  else if
    Option.fold ~none:false ~some:(fun t0 -> Sem.index t < Sem.index t0) o.not_before
  then No
  else
    match o.years with
    | Every -> Yes
    | Biennial (Some y0) -> if (year - y0) mod 2 = 0 then Yes else No
    | Biennial None -> Unsure
    | Not_given_in ys -> if List.mem year ys then No else Unsure
