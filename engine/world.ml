(* Everything loaded from the data files, passed around explicitly. *)

type t = {
  profile : Profile.t;
  categories : Category.t list;
  rules : Rules.t list;
  prereqs : Prereq.t;  (** the catalogue's edges plus your own *)
  notes : string Code.Map.t;  (** open questions about single courses *)
  assumed : Code.Set.t;  (** taken before the plan starts *)
  questions : (string * string) list;  (** open questions no course holds *)
  initial : Edit.state;  (** the catalogue joined with your plan, before any edit *)
  warnings : string list;  (** problems in the course book itself, worked around *)
}

let priority w (st : Edit.state) = Schedule.priority w.prereqs st.ratings

(* intent -> plan *)
let project w (st : Edit.state) =
  let r = Schedule.project w.profile w.prereqs ~priority:(priority w st) st.courses in
  (Schedule.realize r st.courses, r)

let problems w cs r =
  Check.all w.profile w.prereqs w.assumed cs @ Schedule.unplaced_problems r

let interest w (st : Edit.state) c = Rating.effective w.prereqs st.ratings c
