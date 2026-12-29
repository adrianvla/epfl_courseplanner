(* Projection queries over evaluated Plan_constraints: calendar time/slot conflicts,
   violating semesters, per-category header lookup (works seamlessly with wildcard rules!),
   and per-course constraint breakdown. *)
open Course
open Plan_constraint

let cell_forbidden (p : Profile.t) (idx : Course.t Code.Map.t) (t : Sem.t) (d : Slot.day)
    (hr : int) (r : t) =
  if not r.enabled then false
  else
    match r.spec with
    | Forall pred ->
        Filter.eval_time ~idx ~sem:t p d ~start:hr ~stop:(hr + 1) pred = Some false
    | _ -> false

let slot_time_violates (p : Profile.t) (idx : Course.t Code.Map.t) (t : Sem.t) (s : Slot.t)
    (r : t) =
  if not r.enabled then false
  else
    match r.spec with
    | Forall pred ->
        Filter.eval_time ~idx ~sem:t ~kind:s.kind p s.day ~start:s.start ~stop:s.stop pred
        = Some false
    | _ -> false

let offending_slots (p : Profile.t) (idx : Course.t Code.Map.t) (x : Course.t) (ev : eval) =
  match slot x with
  | Some t when ev.rule.enabled ->
      List.filter (fun s -> slot_time_violates p idx t s ev.rule) x.info.slots
  | _ -> []

let slot_conflicts (p : Profile.t) (idx : Course.t Code.Map.t) (cs : Course.t list)
    (t : Sem.t) (x : Course.t) (s : Slot.t) (ev : eval) =
  if not ev.rule.enabled then false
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

let violating_semesters ?(grades = Code.Map.empty) (p : Profile.t)
    (idx : Course.t Code.Map.t) (cs : Course.t list) (ev : eval) =
  if not ev.rule.enabled then []
  else
    match ev.rule.spec with
    | Max_load cap ->
        Profile.future p |> List.filter (fun t -> Plan.sem_ects ~grades cs t > cap)
    | No_clash pred ->
        let relevant = clash_relevant p idx pred in
        Profile.span p
        |> List.filter (fun t -> Week.clash_spans ~relevant (Week.of_semester cs t) <> [])
    | Forall pred ->
        let sem_forbidden t =
          List.for_all
            (fun d ->
              Filter.eval_time ~idx ~sem:t p d ~start:12 ~stop:13 pred = Some false)
            Slot.days
        in
        Profile.span p |> List.filter sem_forbidden
    | _ -> []

(* Find live ECTS / Avg checks for [cat] across ALL evaluated constraints — works
   uniformly for wildcard rules (`at-least all ects *`, `at-least 4.0 avg ba/block/*`)
   AND explicit per-category rules! *)
let find_cat_check ~is_avg (evals : eval list) (cat : Category.t) =
  List.find_map
    (fun (ev : eval) ->
      if not ev.rule.enabled then None
      else
        List.find_opt
          (fun (ck : cat_check) -> ck.is_avg = is_avg && Category.equal ck.cat cat)
          ev.breakdown)
    evals

let find_for_category (evals : eval list) (cat : Category.t) =
  match find_cat_check ~is_avg:false evals cat with
  | Some ck -> Some (ck.ok, ck.detail)
  | None ->
      List.find_map
        (fun (ev : eval) ->
          if not ev.rule.enabled then None
          else
            match ev.rule.spec with
            | Degree_rule (Rules.Ects { filter = Filter.Cat pat; _ })
              when Category.matches_pattern pat cat.id ->
                Some (ev.status = Satisfied, display_name ev.rule ^ " " ^ ev.detail)
            | _ -> None)
        evals

let find_avg_for_category (evals : eval list) (cat : Category.t) =
  find_cat_check ~is_avg:true evals cat

type course_row = {
  hard : bool;
  status : status;
  formula : string;
  detail : string;
}

let for_course ?(grades = Code.Map.empty) ?(equivs = Code.Map.empty) (p : Profile.t)
    (g : Prereq.t) (assumed : Code.Set.t) (idx : Course.t Code.Map.t)
    (cs : Course.t list) (evals : eval list) (x : Course.t) =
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
  let grade_rows =
    match Code.Map.find_opt c grades with
    | None -> []
    | Some gr ->
        let st, det =
          match Grade.outcome grades cs x with
          | Grade.Passed -> (Satisfied, "passed (" ^ Grade.show gr ^ ")")
          | Grade.Compensated ->
              let avg_s =
                match Grade.block_avg grades cs x.counts with
                | Some a -> Printf.sprintf "compensated by %s avg %s" (Category.name x.counts.id) (Grade.show_avg a)
                | None -> "compensated"
              in
              (Advisory, Grade.show gr ^ " — " ^ avg_s)
          | Grade.Failed -> (Violated, Grade.show gr ^ " < 4.0 (0 ECTS)")
          | Grade.Ungraded -> (Satisfied, "ungraded")
        in
        [ { hard = true; status = st; formula = "grade >= 4.0"; detail = det } ]
  in
  let prereq_rows =
    Prereq.into g c
    |> List.filter (fun (e : Prereq.edge) ->
        List.exists (fun b -> Code.Map.mem b idx) e.before)
    |> List.map (fun (e : Prereq.edge) ->
        let hard = e.kind = Required in
        let ok = Check.met ~equivs idx assumed e in
        let where =
          String.concat ", " (List.map (Check.where ~equivs idx assumed) e.before)
        in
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
                  let n = Plan.sem_ects ~grades cs t in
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
  (offer_row :: grade_rows) @ prereq_rows @ rule_rows
