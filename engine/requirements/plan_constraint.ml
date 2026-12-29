(* Unified planning constraint model: every constraint in the app — whether a
   course predicate like (start >= 9), a semester credit cap (max-load 42),
   clash rule (no-clash ...), calendar override funnel (prefer A > B > C),
   prereq/offering check, or degree credit target — is ONE uniform value. *)
open Course

type spec =
  | Forall of Filter.t  (** every chosen future course must satisfy this predicate *)
  | Max_load of int  (** every future semester has ECTS <= n *)
  | No_clash of Filter.t  (** no overlapping counted slots matching this slot filter *)
  | Prefer of Filter.t list
      (** calendar layering/override funnel: earlier predicates win overlapping cells *)
  | Degree_rule of { bound : Rules.bound; measure : Rules.measure }
  | Prereqs_met  (** every required prerequisite taken strictly before *)
  | Recommended_met  (** every recommended prerequisite taken strictly before *)
  | Offered  (** every chosen course placed in a valid offered semester *)

type t = {
  label : string option;  (** optional display name, e.g. "BA · Block A" for degree rules *)
  source : string;
  spec : spec;
  hard : bool;
  enabled : bool;
}

let make ?label ?(hard = false) ?(enabled = true) ~source spec =
  { label; source; spec; hard; enabled }

let display_name (r : t) = Option.value ~default:r.source r.label

type status = Satisfied | Advisory | Violated | Disabled

type eval = {
  rule : t;
  status : status;
  violators : Code.t list;
  detail : string;
  problems : Check.problem list;
}

let constraint_heads = [ "max-load"; "no-clash"; "prefer"; "at-least"; "at-most" ]
let constraint_literals = [ "prereqs-met"; "recommended-met"; "offered"; "no-clash" ]

let default_prefer =
  Filter.[ Slot_kind Slot.Lecture; Slot_kind Slot.Lab; Slot_kind Slot.Exercises ]

let effective_prefer (rules : t list) =
  let custom =
    List.concat_map
      (fun (r : t) ->
        match r.spec with
        | Prefer ps when r.enabled -> ps
        | _ -> [])
      rules
  in
  if custom = [] then default_prefer else custom

(* Rank an entry against an ordered preference funnel [ps]: lower index = higher priority. *)
let prefer_rank (p : Profile.t) (idx : Course.t Code.Map.t) (ps : Filter.t list)
    (e : Week.entry) =
  match Code.Map.find_opt e.code idx with
  | None -> List.length ps
  | Some x ->
      let view = { x with info = { x.info with slots = [ e.slot ] } } in
      let rec go i = function
        | [] -> i
        | pred :: rest -> if Filter.matches ~idx p pred view then i else go (i + 1) rest
      in
      go 0 ps

let is_clash_rule (r : t) =
  match r.spec with
  | No_clash _ -> true
  | _ -> false

let clash_relevant (p : Profile.t) (idx : Course.t Code.Map.t) (pred : Filter.t)
    (e : Week.entry) =
  match Code.Map.find_opt e.code idx with
  | None -> false
  | Some x ->
      Filter.matches ~idx p pred { x with info = { x.info with slots = [ e.slot ] } }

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

let of_degree_rule (r : Rules.t) : t =
  let sec_short =
    match String.lowercase_ascii r.section with
    | "bachelor" -> "BA"
    | "master" -> "MA"
    | _ -> r.section
  in
  let b_word, n =
    match r.bound with
    | Rules.At_least k -> ("at-least", k)
    | Rules.At_most k -> ("at-most", k)
  in
  let m_word, f =
    match r.measure with
    | Rules.Ects f -> ("ects", f)
    | Rules.Distinct f -> ("distinct", f)
  in
  let expr = Filter.to_infix f in
  let wrapped = if String.contains expr ' ' then "(" ^ expr ^ ")" else expr in
  {
    label = Some (Printf.sprintf "%s · %s" sec_short r.what);
    source = Printf.sprintf "%s %d %s %s" b_word n m_word wrapped;
    spec = Degree_rule { bound = r.bound; measure = r.measure };
    hard = true;
    enabled = true;
  }

let default_rules ?(degree_rules = []) (p : Profile.t) =
  (match p.max_load with
  | Some cap ->
      [ make ~hard:true ~source:(Printf.sprintf "max-load %d" cap) (Max_load cap) ]
  | None -> [])
  @ [
      make ~source:"no-clash" (No_clash (Filter.All []));
      make ~source:"prefer lecture > lab > exercises" (Prefer default_prefer);
      make ~hard:true ~source:"prereqs-met" Prereqs_met;
      make ~hard:true ~source:"offered" Offered;
      make ~source:"recommended-met" Recommended_met;
    ]
  @ List.map of_degree_rule degree_rules

(* Effective semester cap used by the scheduler: tightest enabled hard (max-load N),
   or None (uncapped) if the user disabled/removed all hard max-load rules. *)
let effective_max_load ~fallback (rules : t list) =
  let has_any =
    List.exists (fun r -> match r.spec with Max_load _ -> true | _ -> false) rules
  in
  let active =
    List.filter_map
      (fun r -> match r.spec with Max_load n when r.enabled && r.hard -> Some n | _ -> None)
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

let ok_eval ?(detail = "ok") rule =
  { rule; status = Satisfied; violators = []; detail; problems = [] }

let eval_prereq_edges ~kind ~verb (g : Prereq.t) (assumed : Code.Set.t)
    (cs : Course.t list) (r : t) =
  let sev_status = if r.hard then Violated else Advisory in
  let idx = Plan.index cs in
  let unmet =
    List.filter
      (fun (e : Prereq.edge) -> e.kind = kind && not (Check.met idx assumed e))
      g
  in
  let problems =
    List.map
      (fun (e : Prereq.edge) ->
        let where = String.concat ", " (List.map (Check.where idx assumed) e.before) in
        make_problem r e.after
          (Printf.sprintf "%s %s first (%s)" verb (Check.alternatives e) where))
      unmet
  in
  let violators =
    List.sort_uniq Code.compare (List.map (fun (e : Prereq.edge) -> e.after) unmet)
  in
  if violators = [] then ok_eval r
  else
    {
      rule = r;
      status = sev_status;
      violators;
      detail = Printf.sprintf "%d unmet" (List.length violators);
      problems;
    }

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
        if violators = [] then ok_eval r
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
          ok_eval
            ~detail:
              (Printf.sprintf "ok (peak %d/%d %s)" peak_n cap (Profile.short_tag p peak_t))
            r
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
          { rule = r; status = sev_status; violators; detail = "over: " ^ over_str; problems = [] }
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
                (Printf.sprintf "%s %s %d–%d clashes with %s" (Profile.short_tag p t)
                   (Slot.day_name sp.day) sp.start sp.stop others))
            spans_by_sem
        in
        let n = List.length spans_by_sem in
        if n = 0 then ok_eval r
        else
          {
            rule = r;
            status = sev_status;
            violators;
            detail = Printf.sprintf "%d clash%s" n (if n = 1 then "" else "es");
            problems;
          }
    | Prefer ps ->
        ok_eval ~detail:("override order: " ^ String.concat " > " (List.map Filter.to_infix ps)) r
    | Prereqs_met -> eval_prereq_edges ~kind:Required ~verb:"needs" g assumed cs r
    | Recommended_met ->
        eval_prereq_edges ~kind:Recommended ~verb:"should take" g assumed cs r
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
        if violators = [] then ok_eval r
        else
          let has_blocking =
            List.exists (fun (pr : Check.problem) -> pr.severity = Blocking) problems
          in
          {
            rule = r;
            status = (if has_blocking then sev_status else Advisory);
            violators;
            detail =
              Printf.sprintf "%d issue%s" (List.length violators)
                (if List.length violators = 1 then "" else "s");
            problems;
          }
    | Degree_rule { bound; measure } ->
        let tmp : Rules.t = { what = display_name r; section = "Custom"; bound; measure } in
        let have = Rules.have p cs tmp in
        let need = Rules.need tmp in
        let ok = Rules.ok p cs tmp in
        let bound_tag = match bound with At_least _ -> "" | At_most _ -> "≤" in
        let idx = Plan.index cs in
        let violators =
          match (ok, bound, measure) with
          | false, At_most _, (Ects f | Distinct f) ->
              Plan.placed cs
              |> List.filter (Filter.matches ~idx p f)
              |> List.map code |> unique_codes
          | _ -> []
        in
        let delta =
          if ok then ""
          else
            match bound with
            | At_least _ -> Printf.sprintf " (-%d)" (need - have)
            | At_most _ -> Printf.sprintf " (+%d)" (have - need)
        in
        {
          rule = r;
          status = (if ok then Satisfied else sev_status);
          violators;
          detail = Printf.sprintf "%d/%s%d%s" have bound_tag need delta;
          problems = [];
        }

let failed_exams cs =
  cs
  |> List.filter_map (fun x ->
      match x.place with
      | Taken (_, Failed) -> Some (Check.blocking (code x) "failed (what-if)")
      | _ -> None)

(* Build a Filter.t matching a constraint's violating/relevant courses so `f` works on every row. *)
let violator_filter (ev : eval) =
  match ev.rule.spec with
  | Degree_rule { measure = Ects f | Distinct f; _ } -> (Filter.to_infix f, f)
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
