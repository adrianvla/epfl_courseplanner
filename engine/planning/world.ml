(* Everything loaded from the data files, passed around explicitly. *)

type plan_map = {
  kind : Course.listed;
  section : string;  (** "*" matches any section *)
  block : string;  (** "*" matches any block; otherwise substring match (case-insensitive) *)
  category : Category.t;
}

type t = {
  profile : Profile.t;
  available : Program.available;
  categories : Category.t list;
  plan_maps : plan_map list;
  defaults : (Course.listed * Category.t) list;
  rules : Rules.t list;
  prereqs : Prereq.t;  (** the catalogue's edges plus your own *)
  notes : string Code.Map.t;  (** open questions about single courses *)
  assumed : Code.Set.t;  (** taken before the plan starts *)
  questions : (string * string) list;  (** open questions no course holds *)
  initial : Edit.state;  (** the catalogue joined with your plan, before any edit *)
  warnings : string list;  (** problems in the course book itself, worked around *)
}

let contains_ci needle haystack =
  let needle = String.lowercase_ascii needle
  and haystack = String.lowercase_ascii haystack in
  let n = String.length needle in
  let rec go i =
    i + n <= String.length haystack && (String.sub haystack i n = needle || go (i + 1))
  in
  go 0

let match_map (m : plan_map) (r : Course.plan_ref) =
  m.kind = r.kind
  && (m.section = "*" || String.equal m.section r.section)
  && (m.block = "*" || contains_ci m.block r.block)

(* Pure data-driven category resolution from study-plan memberships for the active program. *)
let resolve_course w (prog : Program.t) (x : Course.t) =
  let active_refs = List.filter (Course.plan_matches prog) x.info.plans in
  (* prefer bachelor/master section match over minor when a course appears in both *)
  let ordered_refs =
    let primary, minor =
      List.partition (fun (r : Course.plan_ref) -> r.kind <> Course.In_minor) active_refs
    in
    primary @ minor
  in
  let matched =
    List.find_map
      (fun r ->
        List.find_map
          (fun m -> if match_map m r then Some m.category else None)
          w.plan_maps)
      ordered_refs
  in
  match matched with
  | Some counts -> { x with counts }
  | None -> x

let effective_profile w (st : Edit.state) =
  let max_load =
    Plan_constraint.effective_max_load ~fallback:w.profile.max_load st.constraints
  in
  let p = Profile.with_timeline w.profile st.timeline in
  { p with program = st.program; max_load }

let priority w (st : Edit.state) = Schedule.priority w.prereqs st.ratings

(* intent -> plan (resolving real study-plan blocks + active max-load constraint) *)
let project w (st : Edit.state) =
  let p = effective_profile w st in
  let resolved = List.map (resolve_course w st.program) st.courses in
  let r = Schedule.project p w.prereqs ~priority:(priority w st) resolved in
  (Schedule.realize r resolved, r)

let evaluate_constraints w (st : Edit.state) cs r =
  let p = effective_profile w st in
  List.map (Plan_constraint.evaluate p w.prereqs w.assumed cs r) st.constraints

let problems ?constraints ?profile w cs r =
  let p = Option.value ~default:w.profile profile in
  match constraints with
  | None -> Check.all p w.prereqs w.assumed cs @ Schedule.unplaced_problems r
  | Some rules ->
      let evals = List.map (Plan_constraint.evaluate p w.prereqs w.assumed cs r) rules in
      Plan_constraint.failed_exams cs
      @ List.concat_map (fun (ev : Plan_constraint.eval) -> ev.problems) evals

let interest w (st : Edit.state) c = Rating.effective w.prereqs st.ratings c
