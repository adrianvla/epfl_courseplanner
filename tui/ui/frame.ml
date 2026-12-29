(* Everything derived from App.model once per frame, shared by all widgets and overlays. *)
open Course

type t = {
  m : App.model;
  w : World.t;
  p : Profile.t;
  st : Edit.state;
  cs : Course.t list;  (** projected *)
  idx : Course.t Code.Map.t;
  projection : Schedule.result;
  problems : Check.problem list;
  health : Health.t Code.Map.t;
  grouped : (App.section_key * Course.t list) list;
  visible : Course.t list;
  selected : Course.t option;
  neighbours : Code.t list;  (** prerequisites and dependents of the selected course *)
  latest_moves : Placement.move list;  (** courses displaced by the latest pin edit *)
  constraints : Plan_constraint.eval list;  (** all evaluated constraints, one uniform list *)
  focused_constraint : Plan_constraint.eval option;
      (** active constraint under cursor in `constraints` or live-edited in popup *)
  focused_violators : Code.Set.t;  (** courses conflicting with [focused_constraint] *)
  focused_semesters : Sem.t list;  (** semesters directly violating [focused_constraint] *)
}

let of_model (m : App.model) =
  let w = m.world in
  let st = App.state m in
  let p = World.effective_profile w st in
  let cs, projection = App.project m st in
  let idx = Plan.index cs in
  let selected = Option.bind m.cursor (fun c -> Code.Map.find_opt c idx) in
  let constraints = World.evaluate_constraints w st cs projection in
  let problems =
    Plan_constraint.failed_exams cs
    @ List.concat_map (fun (ev : Plan_constraint.eval) -> ev.problems) constraints
  in
  let neighbours =
    match selected with
    | None -> []
    | Some s ->
        List.concat_map
          (fun (e : Prereq.edge) -> e.before)
          (Prereq.into w.prereqs (code s))
        @ List.map (fun (e : Prereq.edge) -> e.after) (Prereq.out_of w.prereqs (code s))
  in
  let grouped = App.grouped m st cs in
  let latest_moves =
    match selected with
    | None -> []
    | Some s -> Placement.latest_moves w m.edits projection (code s)
  in
  let focused_constraint =
    match m.overlay with
    | Some (Constraint_edit d) -> (
        let text = String.trim d.editor.text in
        match Filter_format.parse_constraint ~profile:p w.categories text with
        | Ok spec ->
            let draft : Plan_constraint.t =
              { source = text; spec; hard = d.hard; enabled = true }
            in
            Some (Plan_constraint.evaluate p w.prereqs w.assumed cs projection draft)
        | Error _ -> None)
    | _ when m.focus = "constraints" -> List.nth_opt constraints m.rule_cursor
    | _ -> None
  in
  let focused_violators =
    match focused_constraint with
    | Some ev -> Code.Set.of_list ev.violators
    | None -> Code.Set.empty
  in
  let focused_semesters =
    match focused_constraint with
    | Some ev -> Plan_constraint.violating_semesters p idx cs ev
    | None -> []
  in
  {
    m;
    w;
    p;
    st;
    cs;
    idx;
    projection;
    problems;
    health = Health.all w.prereqs problems cs;
    grouped;
    visible = List.concat_map snd grouped;
    selected;
    neighbours;
    latest_moves;
    constraints;
    focused_constraint;
    focused_violators;
    focused_semesters;
  }

let health_of f c = Option.value ~default:Health.ok (Code.Map.find_opt c f.health)
let is_selected f c = Some c = f.m.cursor
let is_neighbour f c = Prereq.mem c f.neighbours
let is_focused_violator f c = Code.Set.mem c f.focused_violators
let is_focused_semester f t = List.mem t f.focused_semesters

(* Calendar empty-cell constraint zone: Focused (active rule under cursor/editor),
   Ambient (any other enabled calendar constraint), or None. *)
let cell_zone f t d hrs =
  let forbids_any r =
    List.exists (fun hr -> Plan_constraint.cell_forbidden f.p f.idx t d hr r) hrs
  in
  match f.focused_constraint with
  | Some ev when forbids_any ev.rule -> `Focused
  | _ ->
      if List.exists (fun (ev : Plan_constraint.eval) -> forbids_any ev.rule) f.constraints
      then `Ambient
      else `None

(* Occupied calendar slot conflict level:
   - `Focused: conflicts with the currently inspected / live-edited constraint (flashes!)
   - `Hard: conflicts with an enabled hard constraint (flashes!)
   - `Soft: directly violates an enabled soft time/calendar constraint (steady yellow/amber)
   - `None: clean *)
let slot_conflict f t (e : Week.entry) =
  match Code.Map.find_opt e.code f.idx with
  | None -> `None
  | Some x -> (
      match f.focused_constraint with
      | Some ev when Plan_constraint.slot_conflicts f.p f.idx t x e.slot ev -> `Focused
      | _ ->
          let hits_hard =
            List.exists
              (fun (ev : Plan_constraint.eval) ->
                ev.rule.hard && Plan_constraint.slot_conflicts f.p f.idx t x e.slot ev)
              f.constraints
          in
          if hits_hard then `Hard
          else
            let hits_soft_time =
              List.exists
                (fun (ev : Plan_constraint.eval) ->
                  ev.rule.enabled
                  && Plan_constraint.slot_time_violates f.p f.idx t e.slot ev.rule
                  && Plan_constraint.slot_conflicts f.p f.idx t x e.slot ev)
                f.constraints
            in
            if hits_soft_time then `Soft else `None)

let should_pulse f =
  let focused_active =
    match f.focused_constraint with
    | Some ev -> ev.violators <> [] || f.focused_semesters <> []
    | None -> false
  in
  focused_active
  || List.exists (fun (ev : Plan_constraint.eval) -> ev.status = Violated) f.constraints
