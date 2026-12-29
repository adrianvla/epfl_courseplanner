(* What would pinning this course do? Compare two projections of the same
   intent. No edit is recorded. For candidates, preview choosing and pinning. *)
open Course

type move = { course : Code.t; previous : Sem.t option; next : Sem.t option }

type slot_fit =
  | Fit_ok  (** satisfies all enabled constraints cleanly *)
  | Fit_warn  (** triggers a soft constraint/clash, unsure offer, or ripple shift *)
  | Fit_bad  (** violates a hard constraint, cap, prerequisite, or exclusive conflict *)

type impact = {
  before : int;
  demand : int;
  after : int;
  moves : move list;
  missing : Prereq.edge list;
  conflict : Code.t option;
  uncertain : bool;
  fit : slot_fit;
}

let changes ~except (before : Schedule.result) (after : Schedule.result) =
  Code.Map.merge
    (fun course previous next ->
      if Code.equal course except || previous = next then None
      else Some { course; previous; next })
    before.at after.at
  |> Code.Map.bindings |> List.map snd

(* Evaluate whether placing [x] in [t] causes any enabled constraint in [st] to fail
   specifically for [x] or semester [t], returning (has_hard, has_soft). *)
let constraint_impact (w : World.t) (st : Edit.state) (plan : Course.t list)
    (result : Schedule.result) (x : Course.t) (after_ects : int) =
  let c = code x in
  let evals = World.evaluate_constraints w st plan result in
  let outgoing_dependents =
    Prereq.out_of w.prereqs c |> List.map (fun (e : Prereq.edge) -> e.after)
  in
  let hits (ev : Plan_constraint.eval) =
    if (not ev.rule.enabled) || ev.status = Satisfied then false
    else
      match ev.rule.spec with
      | Max_load cap -> after_ects > cap
      | Prereqs_met | Recommended_met ->
          List.mem c ev.violators
          || List.exists (fun dep -> List.mem dep ev.violators) outgoing_dependents
      | _ -> List.mem c ev.violators
  in
  List.fold_left
    (fun (hard, soft) (ev : Plan_constraint.eval) ->
      if not (hits ev) then (hard, soft)
      else if ev.rule.hard then (true, soft)
      else (hard, true))
    (false, false) evals

let inspect (w : World.t) (st : Edit.state) cs (projected : Schedule.result) x t =
  let grades = World.effective_grades st in
  let before = Plan.sem_ects ~grades cs t in
  let sure =
    match x.choice with
    | Want v -> v.sure
    | _ -> true
  in
  let here = slot x = Some t in
  let demand = before + if here || not sure then 0 else ects x in
  let plan, result =
    if here then (cs, projected)
    else World.project w (Edit.apply st (Edit.Set (code x, Want { sure; pin = Some t })))
  in
  let idx = Plan.index plan in
  let equivs = World.effective_equiv_map w st plan in
  let missing =
    Prereq.into w.prereqs (code x)
    |> List.filter (fun (e : Prereq.edge) ->
        e.kind = Required
        && not (List.exists (Check.satisfies ~equivs idx w.assumed ~at:t) e.before))
  in
  let after = Plan.sem_ects ~grades plan t in
  let moves = changes ~except:(code x) projected result in
  let conflict = Option.map code (Schedule.category_conflict plan result.at x t) in
  let uncertain = Offer.eval x.info.offer t = Offer.Unsure in
  let p = World.effective_profile w st in
  let hard_rule, soft_rule = constraint_impact w st plan result x after in
  let displaces_unplaced = List.exists (fun m -> m.next = None) moves in
  let fit =
    if
      missing <> [] || conflict <> None || Profile.over_cap p after
      || displaces_unplaced || hard_rule
    then Fit_bad
    else if uncertain || moves <> [] || soft_rule then Fit_warn
    else Fit_ok
  in
  { before; demand; after; moves; missing; conflict; uncertain; fit }

(* courses displaced by the latest pin edit on [course], if that was the last edit *)
let latest_moves (w : World.t) edits (current : Schedule.result) course =
  match List.rev edits with
  | Edit.Set (c, Want { pin = Some _; _ }) :: rest when Code.equal c course ->
      let st = Edit.replay w.initial (List.rev rest) in
      let _, previous = World.project w st in
      changes ~except:c previous current
  | _ -> []
