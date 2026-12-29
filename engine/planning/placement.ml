(* What would pinning this course do? Compare two projections of the same
   intent. No edit is recorded. For candidates, preview choosing and pinning. *)
open Course

type move = { course : Code.t; previous : Sem.t option; next : Sem.t option }

type impact = {
  before : int;
  demand : int;
  after : int;
  moves : move list;
  missing : Prereq.edge list;
  conflict : Code.t option;
  uncertain : bool;
}

let changes ~except (before : Schedule.result) (after : Schedule.result) =
  Code.Map.merge
    (fun course previous next ->
      if Code.equal course except || previous = next then None
      else Some { course; previous; next })
    before.at after.at
  |> Code.Map.bindings |> List.map snd

let inspect (w : World.t) st cs (projected : Schedule.result) x t =
  let before = Plan.sem_ects cs t in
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
  let missing =
    Prereq.into w.prereqs (code x)
    |> List.filter (fun (e : Prereq.edge) ->
        e.kind = Required
        && not (List.exists (Check.satisfies idx w.assumed ~at:t) e.before))
  in
  {
    before;
    demand;
    after = Plan.sem_ects plan t;
    moves = changes ~except:(code x) projected result;
    missing;
    conflict = Option.map code (Schedule.category_conflict plan result.at x t);
    uncertain = Offer.eval x.info.offer t = Offer.Unsure;
  }

(* courses displaced by the latest pin edit on [course], if that was the last edit *)
let latest_moves (w : World.t) edits (current : Schedule.result) course =
  match List.rev edits with
  | Edit.Set (c, Want { pin = Some _; _ }) :: rest when Code.equal c course ->
      let st = Edit.replay w.initial (List.rev rest) in
      let _, previous = World.project w st in
      changes ~except:c previous current
  | _ -> []
