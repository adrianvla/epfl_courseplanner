(* Everything loaded from the data files, passed around explicitly. *)

type plan_map = {
  kind : Course.listed;
  section : string;
  block : string;
  category : Category.t;
}

type t = {
  profile : Profile.t;
  available : Program.available;
  categories : Category.t list;
  plan_maps : plan_map list;
  defaults : (Course.listed * Category.t) list;
  rules : Rules.t list;
  prereqs : Prereq.t;
  assumed : Code.Set.t;
  questions : (string * string) list;
  initial : Edit.state;
  warnings : string list;
}

let match_map (m : plan_map) (r : Course.plan_ref) =
  m.kind = r.kind
  && (m.section = "*" || String.equal m.section r.section)
  && (m.block = "*" || Filter.contains_ci m.block r.block)

let resolve_course w (prog : Program.t) (x : Course.t) =
  if x.counts.level = Category.Extra then x
  else
    let active_refs = List.filter (Course.plan_matches prog) x.info.plans in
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

let effective_grades (st : Edit.state) = Equiv.merged_grades st.grades st.equivs

let effective_equiv_map w (st : Edit.state) cs =
  Equiv.satisfied_map (effective_profile w st) cs st.equivs

let priority w (st : Edit.state) = Schedule.priority w.prereqs st.ratings

let apply_category_override w (overrides : Category.id Code.Map.t) (x : Course.t) =
  match Code.Map.find_opt (Course.code x) overrides with
  | None -> x
  | Some id -> (
      match List.find_opt (fun (c : Category.t) -> c.id = id) w.categories with
      | Some counts -> { x with counts }
      | None -> x)

let project w (st : Edit.state) =
  let p = effective_profile w st in
  let resolved =
    st.courses
    |> List.map (resolve_course w st.program)
    |> List.map (apply_category_override w st.categories)
  in
  let equiv_courses =
    st.equivs
    |> List.map (Equiv.to_course w.categories)
    |> List.map (apply_category_override w st.categories)
  in
  let all_courses = resolved @ equiv_courses in
  let r = Schedule.project p w.prereqs ~priority:(priority w st) all_courses in
  (Schedule.realize r all_courses, r)

let evaluate_constraints w (st : Edit.state) cs r =
  let p = effective_profile w st in
  let grades = effective_grades st in
  let equivs = effective_equiv_map w st cs in
  List.map
    (Plan_constraint.evaluate ~categories:w.categories ~grades ~equivs p w.prereqs
       w.assumed cs r)
    st.constraints

let problems ?constraints ?profile ?(grades = Code.Map.empty) ?(equivs = Code.Map.empty) w
    cs r =
  let p = Option.value ~default:w.profile profile in
  match constraints with
  | None ->
      Check.all ~equivs p w.prereqs w.assumed cs
      @ Check.failing_grades grades cs
      @ Schedule.unplaced_problems r
  | Some rules ->
      let evals =
        List.map
          (Plan_constraint.evaluate ~categories:w.categories ~grades ~equivs p w.prereqs
             w.assumed cs r)
          rules
      in
      Check.failing_grades grades cs
      @ List.concat_map (fun (ev : Plan_constraint.eval) -> ev.problems) evals

let interest w (st : Edit.state) c = Rating.effective w.prereqs st.ratings c

(* what makes a course unready to take: a failed exam, a missing prerequisite, a semester
   that doesn't offer it. Only these flow along the prerequisite graph; a timetable or degree
   preference ("lecture -> start >= 10h") is about the plan, not about what a course unlocks *)
let readiness_problems ~grades cs (evals : Plan_constraint.eval list) =
  Check.failing_grades grades cs
  @ List.concat_map
      (fun (ev : Plan_constraint.eval) ->
        match ev.rule.spec with
        | Plan_constraint.Prereqs_met | Recommended_met | Offered -> ev.problems
        | _ -> [])
      evals
