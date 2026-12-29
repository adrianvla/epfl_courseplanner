(* Unified planning constraint model: every constraint in the app — whether a
   course predicate like (no-before 9), a semester credit cap like (max-load 42),
   prereq/offering checks, or a credit-target rule — is ONE uniform, editable,
   toggleable, filterable value. *)
open Course

type spec =
  | Forall of Filter.t  (** every chosen future course must satisfy this predicate *)
  | Max_load of int  (** every future semester has ECTS <= n *)
  | No_clash of Filter.t  (** no overlapping counted slots matching this slot filter *)
  | Degree_rule of { bound : Rules.bound; measure : Rules.measure }
  | Prereqs_met  (** every required prerequisite taken strictly before *)
  | Recommended_met  (** every recommended prerequisite taken strictly before *)
  | Offered  (** every chosen course placed in a valid offered semester *)

type t = {
  source : string;
  spec : spec;
  hard : bool;
  enabled : bool;
}

type status = Satisfied | Advisory | Violated | Disabled

type eval = {
  rule : t;
  status : status;
  violators : Code.t list;
  detail : string;
  problems : Check.problem list;
}

let constraint_heads = [ "max-load"; "no-clash"; "at-least"; "at-most" ]
let constraint_literals = [ "prereqs-met"; "recommended-met"; "offered"; "no-clash" ]

let is_clash_rule (r : t) =
  match r.spec with
  | No_clash _ -> true
  | _ -> false

(* Single-slot relevance predicate for a [No_clash pred] constraint. *)
let clash_relevant (p : Profile.t) (idx : Course.t Code.Map.t) (pred : Filter.t)
    (e : Week.entry) =
  match Code.Map.find_opt e.code idx with
  | None -> false
  | Some x ->
      Filter.matches ~idx p pred { x with info = { x.info with slots = [ e.slot ] } }

(* Combined relevance predicate across all enabled [No_clash] constraints in a plan.
   Returns [None] if the user disabled/removed all [no-clash] constraints. *)
let active_clash_preds (rules : t list) =
  List.filter_map
    (fun (r : t) ->
      match r.spec with
      | No_clash pred when r.enabled -> Some (r, pred)
      | _ -> None)
    rules

let cell_clashes_for (p : Profile.t) (idx : Course.t Code.Map.t) (pred : Filter.t)
    (entries : Week.entry list) =
  Week.clash ~relevant:(clash_relevant p idx pred) entries

let default_rules (p : Profile.t) =
  (match p.max_load with
  | Some cap ->
      [
        {
          source = Printf.sprintf "max-load %d" cap;
          spec = Max_load cap;
          hard = true;
          enabled = true;
        };
      ]
  | None -> [])
  @ [
      { source = "no-clash"; spec = No_clash (Filter.All []); hard = false; enabled = true };
      { source = "prereqs-met"; spec = Prereqs_met; hard = true; enabled = true };
      { source = "offered"; spec = Offered; hard = true; enabled = true };
      {
        source = "recommended-met";
        spec = Recommended_met;
        hard = false;
        enabled = true;
      };
    ]

(* Effective semester cap used by the scheduler: tightest enabled hard (max-load N),
   or None (uncapped) if user disabled/removed all hard max-load rules. *)
let effective_max_load ~fallback (rules : t list) =
  let has_any =
    List.exists
      (fun r ->
        match r.spec with
        | Max_load _ -> true
        | _ -> false)
      rules
  in
  let active =
    List.filter_map
      (fun r ->
        match r.spec with
        | Max_load n when r.enabled && r.hard -> Some n
        | _ -> None)
      rules
  in
  match active with
  | [] -> if has_any then None else fallback
  | n :: rest -> Some (List.fold_left min n rest)

let is_checked_course (p : Profile.t) (x : Course.t) =
  chosen x
  &&
  match slot x with
  | None -> true
  | Some t -> Profile.is_future p t

let make_problem (r : t) code text =
  if r.hard then Check.blocking code text else Check.advisory code text

let evaluate (p : Profile.t) (g : Prereq.t) (assumed : Code.Set.t) (cs : Course.t list)
    (proj : Schedule.result) (r : t) =
  if not r.enabled then
    { rule = r; status = Disabled; violators = []; detail = "off"; problems = [] }
  else
    let sev_status = if r.hard then Violated else Advisory in
    let unique_codes xs = List.sort_uniq Code.compare xs in
    match r.spec with
    | Forall pred ->
        let idx = Plan.index cs in
        let bad =
          List.filter
            (fun x -> is_checked_course p x && not (Filter.matches ~idx p pred x))
            cs
        in
        let violators = unique_codes (List.map code bad) in
        let problems =
          List.map (fun c -> make_problem r c ("violates " ^ r.source)) violators
        in
        if violators = [] then
          { rule = r; status = Satisfied; violators = []; detail = "ok"; problems = [] }
        else
          {
            rule = r;
            status = sev_status;
            violators;
            detail = Printf.sprintf "%d violate" (List.length violators);
            problems;
          }
    | Max_load cap ->
        let future = Profile.future p in
        let loads = List.map (fun t -> (t, Plan.sem_ects cs t)) future in
        let over = List.filter (fun (_, n) -> n > cap) loads in
        let peak_t, peak_n =
          List.fold_left
            (fun (bt, bn) (t, n) -> if n > bn then (t, n) else (bt, bn))
            (List.hd future, 0) loads
        in
        if over = [] then
          {
            rule = r;
            status = Satisfied;
            violators = [];
            detail =
              Printf.sprintf "ok (peak %d/%d %s)" peak_n cap (Profile.short_tag p peak_t);
            problems = [];
          }
        else
          let violators =
            over
            |> List.concat_map (fun (t, _) ->
                Plan.in_sem cs t |> List.filter counted |> List.map code)
            |> unique_codes
          in
          let over_str =
            String.concat ", "
              (List.map
                 (fun (t, n) -> Printf.sprintf "%s=%d/%d" (Profile.short_tag p t) n cap)
                 over)
          in
          {
            rule = r;
            status = sev_status;
            violators;
            detail = "over: " ^ over_str;
            problems = [];
          }
    | No_clash pred ->
        let idx = Plan.index cs in
        let relevant = clash_relevant p idx pred in
        let spans_by_sem =
          Profile.future p
          |> List.concat_map (fun t ->
              Week.clash_spans ~relevant (Week.of_semester cs t)
              |> List.map (fun sp -> (t, sp)))
        in
        let violators =
          spans_by_sem
          |> List.concat_map (fun (_, (sp : Week.clash_span)) -> sp.codes)
          |> unique_codes
        in
        let problems =
          List.map
            (fun (t, (sp : Week.clash_span)) ->
              let primary = List.hd sp.codes in
              let others =
                List.tl sp.codes |> List.map Code.to_string |> String.concat " × "
              in
              make_problem r primary
                (Printf.sprintf "%s %s %d–%d clashes with %s"
                   (Profile.short_tag p t) (Slot.day_name sp.day) sp.start sp.stop others))
            spans_by_sem
        in
        let n = List.length spans_by_sem in
        if n = 0 then
          { rule = r; status = Satisfied; violators = []; detail = "ok"; problems = [] }
        else
          {
            rule = r;
            status = sev_status;
            violators;
            detail = Printf.sprintf "%d clash%s" n (if n = 1 then "" else "es");
            problems;
          }
    | Prereqs_met ->
        let idx = Plan.index cs in
        let unmet =
          g
          |> List.filter (fun (e : Prereq.edge) ->
              e.kind = Required && not (Check.met idx assumed e))
        in
        let problems =
          List.map
            (fun (e : Prereq.edge) ->
              let where =
                String.concat ", " (List.map (Check.where idx assumed) e.before)
              in
              make_problem r e.after
                (Printf.sprintf "needs %s first (%s)" (Check.alternatives e) where))
            unmet
        in
        let violators = unique_codes (List.map (fun (e : Prereq.edge) -> e.after) unmet) in
        if violators = [] then
          { rule = r; status = Satisfied; violators = []; detail = "ok"; problems = [] }
        else
          {
            rule = r;
            status = sev_status;
            violators;
            detail = Printf.sprintf "%d unmet" (List.length violators);
            problems;
          }
    | Recommended_met ->
        let idx = Plan.index cs in
        let unmet =
          g
          |> List.filter (fun (e : Prereq.edge) ->
              e.kind = Recommended && not (Check.met idx assumed e))
        in
        let problems =
          List.map
            (fun (e : Prereq.edge) ->
              let where =
                String.concat ", " (List.map (Check.where idx assumed) e.before)
              in
              make_problem r e.after
                (Printf.sprintf "should take %s first (%s)" (Check.alternatives e) where))
            unmet
        in
        let violators = unique_codes (List.map (fun (e : Prereq.edge) -> e.after) unmet) in
        if violators = [] then
          { rule = r; status = Satisfied; violators = []; detail = "ok"; problems = [] }
        else
          {
            rule = r;
            status = sev_status;
            violators;
            detail = Printf.sprintf "%d unmet" (List.length violators);
            problems;
          }
    | Offered ->
        let raw =
          Check.placement p cs
          |> List.filter (fun (pr : Check.problem) -> pr.text <> "failed (what-if)")
        in
        let unplaced =
          List.map (fun c -> make_problem r c "nowhere ahead can take it") proj.unplaced
        in
        let problems =
          List.map
            (fun (pr : Check.problem) ->
              if pr.severity = Blocking then make_problem r pr.code pr.text else pr)
            raw
          @ unplaced
        in
        let violators =
          unique_codes (List.map (fun (pr : Check.problem) -> pr.code) problems)
        in
        if violators = [] then
          { rule = r; status = Satisfied; violators = []; detail = "ok"; problems = [] }
        else
          let has_blocking =
            List.exists (fun (pr : Check.problem) -> pr.severity = Blocking) problems
          in
          {
            rule = r;
            status = (if has_blocking then sev_status else Advisory);
            violators;
            detail = Printf.sprintf "%d issue%s" (List.length violators) (if List.length violators = 1 then "" else "s");
            problems;
          }
    | Degree_rule { bound; measure } ->
        let tmp : Rules.t = { what = r.source; section = "Custom"; bound; measure } in
        let have = Rules.have p cs tmp in
        let need = Rules.need tmp in
        let ok = Rules.ok p cs tmp in
        let sym =
          match bound with
          | At_least _ -> "≥"
          | At_most _ -> "≤"
        in
        let idx = Plan.index cs in
        let matching_codes =
          match measure with
          | Ects f | Distinct f ->
              cs |> List.filter (Filter.matches ~idx p f) |> List.map code |> unique_codes
        in
        {
          rule = r;
          status = (if ok then Satisfied else sev_status);
          violators = (if ok then [] else matching_codes);
          detail = Printf.sprintf "%d %s %d" have sym need;
          problems = [];
        }

let failed_exams cs =
  cs
  |> List.filter_map (fun x ->
      match x.place with
      | Taken (_, Failed) -> Some (Check.blocking (code x) "failed (what-if)")
      | _ -> None)

(* Build a Filter.t that matches exactly a constraint's violating courses so `f` works on EVERY row. *)
let violator_filter (ev : eval) =
  match ev.rule.spec with
  | Forall pred when ev.violators = [] ->
      (Printf.sprintf "not (%s)" ev.rule.source, Filter.Not pred)
  | _ -> (
      match ev.violators with
      | [] -> ("", Filter.All [])
      | [ c ] ->
          let s = Code.to_string c in
          ("code " ^ s, Filter.Search (Code, s))
      | cs ->
          let parts = List.map (fun c -> "code " ^ Code.to_string c) cs in
          ( String.concat " or " parts,
            Filter.Any (List.map (fun c -> Filter.Search (Code, Code.to_string c)) cs) ))

(* ── calendar & semester conflict queries (shared by both calendars, projection, detail) ── *)

(* Does [r] forbid ANY slot placed at semester [t], day [d], hour [hr..hr+1]? *)
let cell_forbidden (p : Profile.t) (idx : Course.t Code.Map.t) (t : Sem.t)
    (d : Slot.day) (hr : int) (r : t) =
  if (not r.enabled) || not (Profile.is_future p t) then false
  else
    match r.spec with
    | Forall pred ->
        Filter.eval_time ~idx ~sem:t p d ~start:hr ~stop:(hr + 1) pred = Some false
    | _ -> false

(* Does a specific slot [s] of course [x] in semester [t] directly trigger a
   time/calendar violation of [r]? *)
let slot_time_violates (p : Profile.t) (idx : Course.t Code.Map.t) (t : Sem.t)
    (s : Slot.t) (r : t) =
  if (not r.enabled) || not (Profile.is_future p t) then false
  else
    match r.spec with
    | Forall pred ->
        Filter.eval_time ~idx ~sem:t ~kind:s.kind p s.day ~start:s.start ~stop:s.stop pred
        = Some false
    | _ -> false

(* Offending time slots of course [x] for rule [ev], if [ev] is a time/calendar rule. *)
let offending_slots (p : Profile.t) (idx : Course.t Code.Map.t) (x : Course.t) (ev : eval)
    =
  match slot x with
  | Some t when ev.rule.enabled ->
      List.filter (fun s -> slot_time_violates p idx t s ev.rule) x.info.slots
  | _ -> []

(* Does slot [s] of course [x] in semester [t] conflict with [ev]?
   For time/day constraints (e.g. (start >= 9)), highlights ONLY the offending slot(s)
   of [x]; for non-time course rules (e.g. recommended-met, max-load), highlights all
   slots of [x] when [x] violates [ev]. *)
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
