(* Projection queries over evaluated Plan_constraints: calendar time/slot conflicts,
   violating semesters, category header lookup, and per-course constraint breakdown. *)
open Course
open Plan_constraint

(* Does [r] forbid ANY slot placed at semester [t], day [d], hour [hr..hr+1]? *)
let cell_forbidden (p : Profile.t) (idx : Course.t Code.Map.t) (t : Sem.t) (d : Slot.day)
    (hr : int) (r : t) =
  if (not r.enabled) || not (Profile.is_future p t) then false
  else
    match r.spec with
    | Forall pred ->
        Filter.eval_time ~idx ~sem:t p d ~start:hr ~stop:(hr + 1) pred = Some false
    | _ -> false

(* Does a specific slot [s] in semester [t] directly trigger a time/calendar violation of [r]? *)
let slot_time_violates (p : Profile.t) (idx : Course.t Code.Map.t) (t : Sem.t) (s : Slot.t)
    (r : t) =
  if (not r.enabled) || not (Profile.is_future p t) then false
  else
    match r.spec with
    | Forall pred ->
        Filter.eval_time ~idx ~sem:t ~kind:s.kind p s.day ~start:s.start ~stop:s.stop pred
        = Some false
    | _ -> false

(* Offending time slots of course [x] for rule [ev], if [ev] is a time/calendar rule. *)
let offending_slots (p : Profile.t) (idx : Course.t Code.Map.t) (x : Course.t) (ev : eval) =
  match slot x with
  | Some t when ev.rule.enabled ->
      List.filter (fun s -> slot_time_violates p idx t s ev.rule) x.info.slots
  | _ -> []

(* Does slot [s] of course [x] in semester [t] conflict with [ev]?
   For time/day constraints, highlights ONLY the offending slot(s) of [x];
   for non-time course rules (e.g. recommended-met, max-load), highlights all slots of [x]. *)
let slot_conflicts (p : Profile.t) (idx : Course.t Code.Map.t) (cs : Course.t list)
    (t : Sem.t) (x : Course.t) (s : Slot.t) (ev : eval) =
  if (not ev.rule.enabled) || not (Profile.is_future p t) then false
  else if not (List.mem (code x) ev.violators) then false
  else
    match ev.rule.spec with
    | No_clash pred ->
        let here = Week.of_semester cs t in
        let relevant = clash_relevant p idx pred in
        let rec any_hr hr =
          if hr >= s.stop then false
          else
            let es = Week.cell here s.day hr in
            let hits =
              Week.clash ~relevant es
              && List.exists
                   (fun (e : Week.entry) ->
                     Code.equal e.code (code x) && e.slot = s && relevant e)
                   es
            in
            hits || any_hr (hr + 1)
        in
        any_hr s.start
    | _ ->
        let specific =
          List.filter (fun sl -> slot_time_violates p idx t sl ev.rule) x.info.slots
        in
        if specific <> [] then List.mem s specific else true

(* Semesters directly violating [ev] (for flashing semester headers & ECTS loads). *)
let violating_semesters (p : Profile.t) (idx : Course.t Code.Map.t) (cs : Course.t list)
    (ev : eval) =
  if not ev.rule.enabled then []
  else
    match ev.rule.spec with
    | Max_load cap ->
        Profile.future p |> List.filter (fun t -> Plan.sem_ects cs t > cap)
    | Forall pred ->
        let sem_forbidden t =
          List.for_all
            (fun d ->
              Filter.eval_time ~idx ~sem:t p d ~start:12 ~stop:13 pred = Some false)
            Slot.days
        in
        Profile.future p |> List.filter sem_forbidden
    | _ -> []

(* Find the live enabled Degree_rule eval matching [cat] (by id or group). *)
let find_for_category (evals : eval list) (cat : Category.t) =
  List.find_opt
    (fun (ev : eval) ->
      ev.rule.enabled
      &&
      match ev.rule.spec with
      | Degree_rule { measure = Rules.Ects (Filter.Is id); _ } -> id = cat.id
      | Degree_rule { measure = Rules.Ects (Filter.Group g); _ } -> cat.group = Some g
      | _ -> false)
    evals

type course_row = {
  hard : bool;
  status : status;
  formula : string;
  detail : string;
}

(* Per-course projection for the inspector, derived from live [evals], [restriction], and [Prereq]. *)
let for_course (p : Profile.t) (g : Prereq.t) (assumed : Code.Set.t)
    (idx : Course.t Code.Map.t) (cs : Course.t list) (evals : eval list) (x : Course.t) =
  let c = code x in
  let cur = slot x in
  let offer_row =
    let seasons =
      match x.info.offer.seasons with
      | [ Sem.Autumn ] -> "autumn"
      | [ Sem.Spring ] -> "spring"
      | _ -> "autumn or spring"
    in
    let status, detail =
      match cur with
      | None -> (Satisfied, "eligible: " ^ seasons)
      | Some t -> (
          match restriction p x t with
          | Some r -> (Violated, restriction_text p x r)
          | None -> (
              match Offer.eval x.info.offer t with
              | Offer.Yes -> (Satisfied, "offered in " ^ Profile.short_tag p t)
              | Offer.Unsure -> (Advisory, Profile.short_tag p t ^ " offering uncertain")
              | Offer.No -> (Violated, "not offered in " ^ Profile.short_tag p t)))
    in
    { hard = true; status; formula = "offered (" ^ seasons ^ ")"; detail }
  in
  let prereq_rows =
    Prereq.into g c
    |> List.filter (fun (e : Prereq.edge) ->
        List.exists (fun b -> Code.Map.mem b idx) e.before)
    |> List.map (fun (e : Prereq.edge) ->
        let hard = e.kind = Required in
        let ok = Check.met idx assumed e in
        let where = String.concat ", " (List.map (Check.where idx assumed) e.before) in
        {
          hard;
          status = (if ok then Satisfied else if hard then Violated else Advisory);
          formula = Printf.sprintf "after %s" (Check.alternatives e);
          detail = (if ok then "met (" ^ where ^ ")" else where);
        })
  in
  let rule_rows =
    evals
    |> List.filter_map (fun (ev : eval) ->
        if not ev.rule.enabled then None
        else
          match ev.rule.spec with
          | Max_load cap -> (
              match cur with
              | Some t when Profile.is_future p t ->
                  let n = Plan.sem_ects cs t in
                  let over = n > cap in
                  Some
                    {
                      hard = ev.rule.hard;
                      status =
                        (if not over then Satisfied
                         else if ev.rule.hard then Violated
                         else Advisory);
                      formula = ev.rule.source;
                      detail =
                        Printf.sprintf "%s has %d/%d (%s)" (Profile.short_tag p t) n cap
                          (if over then Printf.sprintf "%d over" (n - cap)
                           else Printf.sprintf "%d free" (cap - n));
                    }
              | _ -> None)
          | Forall _ | No_clash _ ->
              let hits = List.mem c ev.violators in
              Some
                {
                  hard = ev.rule.hard;
                  status =
                    (if not hits then Satisfied
                     else if ev.rule.hard then Violated
                     else Advisory);
                  formula = display_name ev.rule;
                  detail =
                    (if not hits then "ok"
                     else if is_clash_rule ev.rule then "clashes in timetable"
                     else "violated");
                }
          | _ -> None)
  in
  (offer_row :: prereq_rows) @ rule_rows
