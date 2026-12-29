(* Everything derived from App.model once per frame, shared by all widgets and overlays. *)
open Course

type t = {
  m : App.model;
  w : World.t;
  p : Profile.t;
  st : Edit.state;
  grades : Grade.t Code.Map.t;  (** effective grades including forwarded equivalence GPAs *)
  equivs : (Code.t * Sem.t) Code.Map.t;  (** equivalence-satisfied courses with semester *)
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
  prefer_order : Filter.t list;  (** active calendar override funnel (default: lecture > lab > exercises) *)
  selected_fits : (Sem.t * Placement.slot_fit) list;
      (** constraint-checked fit of [selected] in each eligible future semester *)
}

let of_model (m : App.model) =
  let w = m.world in
  let st = App.state m in
  let p = World.effective_profile w st in
  let cs, projection = App.project m st in
  let grades = World.effective_grades st in
  let equivs = World.effective_equiv_map w st cs in
  let idx = Plan.index cs in
  let selected = Option.bind m.cursor (fun c -> Code.Map.find_opt c idx) in
  let constraints = World.evaluate_constraints w st cs projection in
  let problems =
    Check.failing_grades grades cs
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
              { label = None; source = text; spec; hard = d.hard; enabled = true }
            in
            Some
              (Plan_constraint.evaluate ~categories:w.categories ~grades ~equivs p
                 w.prereqs w.assumed cs projection draft)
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
    | Some ev -> Constraint_query.violating_semesters ~grades p idx cs ev
    | None -> []
  in
  let prefer_order =
    match focused_constraint with
    | Some { rule = { spec = Plan_constraint.Prefer ps; enabled = true; _ }; _ } -> ps
    | _ ->
        Plan_constraint.effective_prefer
          (List.map (fun (ev : Plan_constraint.eval) -> ev.rule) constraints)
  in
  let selected_fits =
    match selected with
    | Some x -> (
        match x.choice with
        | Took _ -> []
        | _ ->
            Profile.future p
            |> List.filter (possible p x)
            |> List.map (fun t -> (t, (Placement.inspect w st cs projection x t).fit)))
    | None -> []
  in
  {
    m;
    w;
    p;
    st;
    grades;
    equivs;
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
    prefer_order;
    selected_fits;
  }

let health_of f c = Option.value ~default:Health.ok (Code.Map.find_opt c f.health)
let is_selected f c = Some c = f.m.cursor
let is_neighbour f c = Prereq.mem c f.neighbours
let is_focused_violator f c = Code.Set.mem c f.focused_violators
let is_focused_semester f t = List.mem t f.focused_semesters
let selected_fit_at f t = List.assoc_opt t f.selected_fits

(* True when the remembered selected course [f.selected] currently violates [ev].
   Persists across focus changes (e.g. moving from catalogue into constraints) so
   the user never loses sight of which constraints collided with their course. *)
let constraint_hits_selected f (ev : Plan_constraint.eval) =
  match f.selected with
  | None -> false
  | Some x -> ev.rule.enabled && List.mem (code x) ev.violators

let selected_constraint_hits f =
  List.filter (constraint_hits_selected f) f.constraints

type alert_kind = Clash | Rule

let focused_alert_kind f =
  match f.focused_constraint with
  | Some ev when Plan_constraint.is_clash_rule ev.rule -> Some Clash
  | Some _ -> Some Rule
  | None -> None

(* Active [No_clash] slot predicates: when inspecting a [no-clash ...] rule, scoped
   to that exact rule; otherwise the union of all enabled [no-clash] constraints. *)
let active_clash_preds f =
  match f.focused_constraint with
  | Some ev -> (
      match ev.rule.spec with
      | Plan_constraint.No_clash pred when ev.rule.enabled -> [ (ev.rule, pred) ]
      | _ -> Plan_constraint.active_clash_preds (List.map (fun e -> e.Plan_constraint.rule) f.constraints))
  | None ->
      Plan_constraint.active_clash_preds (List.map (fun e -> e.Plan_constraint.rule) f.constraints)

let cell_clashes f t here d hrs =
  let preds = active_clash_preds f in
  if preds = [] || not (Profile.is_future f.p t) then false
  else
    List.exists
      (fun (_, pred) ->
        List.exists
          (fun hr -> Plan_constraint.cell_clashes_for f.p f.idx pred (Week.cell here d hr))
          hrs)
      preds

let sem_clash_spans f t =
  let preds = active_clash_preds f in
  if preds = [] || not (Profile.is_future f.p t) then []
  else
    let here = Week.of_semester f.cs t in
    preds
    |> List.concat_map (fun (_, pred) ->
        let relevant = Plan_constraint.clash_relevant f.p f.idx pred in
        Week.clash_spans ~relevant here)
    |> List.sort_uniq compare

(* Calendar empty-cell constraint zone: Focused (active rule under cursor/editor),
   Ambient (any other enabled calendar constraint), or None. *)
let cell_zone f t d hrs =
  let forbids_any r =
    List.exists (fun hr -> Constraint_query.cell_forbidden f.p f.idx t d hr r) hrs
  in
  match f.focused_constraint with
  | Some ev when forbids_any ev.rule -> `Focused
  | _ ->
      if List.exists (fun (ev : Plan_constraint.eval) -> forbids_any ev.rule) f.constraints
      then `Ambient
      else `None

(* Occupied calendar slot non-clash rule conflict level:
   - `Focused: conflicts with the currently inspected / live-edited rule (flashes amber!)
   - `Hard: conflicts with an enabled hard rule (flashes amber!)
   - `Soft: directly violates an enabled soft time/calendar rule (steady yellow/amber)
   - `None: clean *)
let slot_conflict f t (e : Week.entry) =
  match Code.Map.find_opt e.code f.idx with
  | None -> `None
  | Some x -> (
      match f.focused_constraint with
      | Some ev
        when (not (Plan_constraint.is_clash_rule ev.rule))
             && Constraint_query.slot_conflicts f.p f.idx f.cs t x e.slot ev ->
          `Focused
      | _ ->
          let hits_hard =
            List.exists
              (fun (ev : Plan_constraint.eval) ->
                (not (Plan_constraint.is_clash_rule ev.rule))
                && ev.rule.hard
                && Constraint_query.slot_conflicts f.p f.idx f.cs t x e.slot ev)
              f.constraints
          in
          if hits_hard then `Hard
          else
            let hits_soft_time =
              List.exists
                (fun (ev : Plan_constraint.eval) ->
                  (not (Plan_constraint.is_clash_rule ev.rule))
                  && ev.rule.enabled
                  && Constraint_query.slot_time_violates f.p f.idx t e.slot ev.rule
                  && Constraint_query.slot_conflicts f.p f.idx f.cs t x e.slot ev)
                f.constraints
            in
            if hits_soft_time then `Soft else `None)

(* Canonical calendar cell ordering/override funnel shared by BOTH `weeks` and `calendar`:
   1. Focused non-clash rule conflict (when inspecting a rule)
   2. Active `prefer A > B > C` override funnel (default: lecture > lab > exercises)
   3. Selected course
   4. Counted (in) over tentative (maybe)
   5. Deterministic code order *)
let resolve_cell f t (es : Week.entry list) =
  let rank (e : Week.entry) =
    let rule_r =
      match slot_conflict f t e with
      | `Focused -> 0
      | `Hard -> 1
      | `Soft -> 2
      | `None -> 3
    in
    let pref_r = Plan_constraint.prefer_rank f.p f.idx f.prefer_order e in
    let sel_r = if is_selected f e.code then 0 else 1 in
    let cnt_r = if e.counted then 0 else 1 in
    (rule_r, pref_r, sel_r, cnt_r, Code.to_string e.code)
  in
  List.stable_sort (fun a b -> compare (rank a) (rank b)) es

(* Strongest incoming and outgoing prerequisite kinds for [c], powering uniform
   →CODE / CODE→ / →CODE→ DAG arrows across catalogue, detail, constraints, and calendars.
   For courses in the plan, arrows reflect edges within the plan; for unchosen candidates,
   arrows reflect edges against the catalog so you see dependencies while picking courses. *)
let dag_kinds f c =
  let in_plan code_ =
    match Code.Map.find_opt code_ f.idx with
    | Some x -> x.choice <> Out
    | None -> false
  in
  let self_in_plan = in_plan c in
  let relevant code_ =
    if self_in_plan then in_plan code_ else Code.Map.mem code_ f.idx
  in
  let strongest = function
    | [] -> None
    | es ->
        if List.exists (fun (e : Prereq.edge) -> e.kind = Prereq.Required) es then
          Some Prereq.Required
        else Some Prereq.Recommended
  in
  let incoming =
    Prereq.into f.w.prereqs c
    |> List.filter (fun (e : Prereq.edge) -> List.exists relevant e.before)
  in
  let outgoing =
    Prereq.out_of f.w.prereqs c
    |> List.filter (fun (e : Prereq.edge) -> relevant e.after)
  in
  (strongest incoming, strongest outgoing)

(* Preview slot for the currently selected course [f.selected] in an OTHER eligible
   future semester [t], so moving through courses flashes where they would land/clash. *)
let preview_slot_at f t d hrs =
  match f.selected with
  | Some x when Profile.is_future f.p t && slot x <> Some t && possible f.p x t ->
      List.find_opt
        (fun (s : Slot.t) -> List.exists (fun hr -> Slot.covers s d hr) hrs)
        x.info.slots
  | _ -> None

let preview_would_clash f t (s : Slot.t) (es : Week.entry list) =
  match f.selected with
  | None -> false
  | Some x ->
      let preds = active_clash_preds f in
      if preds = [] || not (Profile.is_future f.p t) then false
      else
        let fake : Week.entry =
          { code = code x; kind = s.kind; slot = s; counted = true }
        in
        List.exists
          (fun (_, pred) -> Plan_constraint.cell_clashes_for f.p f.idx pred (fake :: es))
          preds

let preview_violates_time f t (s : Slot.t) =
  List.exists
    (fun (ev : Plan_constraint.eval) ->
      Constraint_query.slot_time_violates f.p f.idx t s ev.rule)
    f.constraints

type conflict = [ `None | `Soft | `Hard | `Focused ]
type zone = [ `Focused | `Ambient | `None ]
type preview_kind = Preview_clash | Preview_rule | Preview_clean of Slot.kind

type cell_state =
  | Cell_preview of { kind : preview_kind; course : Course.t }
  | Cell_clash of { entries : (Week.entry * conflict) list; focused_rule : bool }
  | Cell_occupied of { entry : Week.entry; conflict : conflict }
  | Cell_empty of zone

let distinct_entries f t (es : Week.entry list) =
  let ordered = resolve_cell f t es in
  List.fold_left
    (fun acc (e : Week.entry) ->
      if List.exists (fun (x : Week.entry) -> Code.equal x.code e.code) acc then acc
      else acc @ [ e ])
    [] ordered

let classify_cell f t here d hrs =
  let es = List.concat_map (fun hr -> Week.cell here d hr) hrs in
  let preview =
    if not f.m.flash_on then None
    else
      match (f.selected, preview_slot_at f t d hrs) with
      | Some course, Some s ->
          let kind =
            if preview_would_clash f t s es then Preview_clash
            else if preview_violates_time f t s then Preview_rule
            else Preview_clean s.kind
          in
          Some (Cell_preview { kind; course })
      | _ -> None
  in
  match preview with
  | Some p -> p
  | None ->
      if cell_clashes f t here d hrs then
        let entries =
          distinct_entries f t es |> List.map (fun e -> (e, slot_conflict f t e))
        in
        let focused_rule = List.exists (fun (_, c) -> c = `Focused) entries in
        Cell_clash { entries; focused_rule }
      else
        match resolve_cell f t es with
        | [] -> Cell_empty (cell_zone f t d hrs)
        | entry :: _ -> Cell_occupied { entry; conflict = slot_conflict f t entry }

let has_multi_week_preview f =
  match f.selected with
  | Some x when x.info.slots <> [] ->
      List.exists
        (fun t -> slot x <> Some t && possible f.p x t)
        (Profile.future f.p)
  | _ -> false

let should_pulse f =
  let focused_active =
    match f.focused_constraint with
    | Some ev -> ev.violators <> [] || f.focused_semesters <> []
    | None -> false
  in
  let selected_collides = selected_constraint_hits f <> [] in
  let has_active_clash =
    List.exists
      (fun (ev : Plan_constraint.eval) ->
        Plan_constraint.is_clash_rule ev.rule && ev.violators <> [])
      f.constraints
  in
  f.m.show_names || focused_active || selected_collides || has_active_clash
  || has_multi_week_preview f
  || List.exists (fun (ev : Plan_constraint.eval) -> ev.status = Violated) f.constraints
