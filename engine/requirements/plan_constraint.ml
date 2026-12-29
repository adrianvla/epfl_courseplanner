(* Unified planning constraint model: every constraint in the app — whether a
   course predicate (`exercises or start >= 10`), credit cap (`max-load 42`),
   clash rule (`no-clash`), calendar override funnel (`prefer lecture > lab > exercises`),
   prereq/offering check, or strictly typed wildcard tree rule (`at-least 4.0 avg ba/block/*`,
   `at-least all ects *`) — is ONE uniform value. *)
open Course

type spec =
  | Forall of Filter.t
  | Max_load of int
  | No_clash of Filter.t
  | Prefer of Filter.t list
  | Degree_rule of Rules.spec
  | Prereqs_met
  | Recommended_met
  | Offered

type t = {
  label : string option;
  source : string;
  spec : spec;
  hard : bool;
  enabled : bool;
}

let make ?label ?(hard = false) ?(enabled = true) ~source spec =
  { label; source; spec; hard; enabled }

let display_name (r : t) = Option.value ~default:r.source r.label

type status = Satisfied | Advisory | Violated | Disabled

type cat_check = {
  cat : Category.t;
  is_avg : bool;
  ok : bool;
  detail : string;
}

type eval = {
  rule : t;
  status : status;
  violators : Code.t list;
  detail : string;
  problems : Check.problem list;
  breakdown : cat_check list;
}

let constraint_heads = [ "max-load"; "no-clash"; "prefer"; "at-least"; "at-most" ]
let constraint_literals = [ "prereqs-met"; "recommended-met"; "offered"; "no-clash" ]

let default_prefer =
  Filter.[ Slot_kind Slot.Lecture; Slot_kind Slot.Lab; Slot_kind Slot.Exercises ]

let effective_prefer (rules : t list) =
  let custom =
    List.concat_map
      (fun (r : t) -> match r.spec with Prefer ps when r.enabled -> ps | _ -> [])
      rules
  in
  if custom = [] then default_prefer else custom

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
  match r.spec with No_clash _ -> true | _ -> false

let clash_relevant (p : Profile.t) (idx : Course.t Code.Map.t) (pred : Filter.t)
    (e : Week.entry) =
  match Code.Map.find_opt e.code idx with
  | None -> false
  | Some x ->
      Filter.matches ~idx p pred { x with info = { x.info with slots = [ e.slot ] } }

let active_clash_preds (rules : t list) =
  List.filter_map
    (fun (r : t) ->
      match r.spec with No_clash pred when r.enabled -> Some (r, pred) | _ -> None)
    rules

let cell_clashes_for (p : Profile.t) (idx : Course.t Code.Map.t) (pred : Filter.t)
    (entries : Week.entry list) =
  Week.clash ~relevant:(clash_relevant p idx pred) entries

let wrap_filter f =
  let expr = Filter.to_infix f in
  if String.contains expr ' ' then "(" ^ expr ^ ")" else expr

let of_degree_rule (r : Rules.t) : t =
  let sec_short =
    match String.lowercase_ascii r.section with
    | "bachelor" -> "BA"
    | "master" -> "MA"
    | "degree" -> "All"
    | _ -> r.section
  in
  let source =
    match r.spec with
    | Rules.Ects { filter; op; limit } ->
        Printf.sprintf "ects %s %s %dcr" (wrap_filter filter) (Filter.comp_to_string op)
          limit
    | Rules.Distinct { filter; op; limit } ->
        Printf.sprintf "distinct %s %s %d" (wrap_filter filter) (Filter.comp_to_string op)
          limit
    | Rules.Target_ects filter -> Printf.sprintf "ects %s >= target" (wrap_filter filter)
    | Rules.Avg { filter; op; limit } ->
        Printf.sprintf "avg %s %s %s" (wrap_filter filter) (Filter.comp_to_string op)
          (Grade.show_gpa limit)
  in
  {
    label = Some (Printf.sprintf "%s · %s" sec_short r.what);
    source;
    spec = Degree_rule r.spec;
    hard = true;
    enabled = true;
  }

let default_rules ?(degree_rules = []) (p : Profile.t) =
  (match p.max_load with
  | Some cap ->
      [ make ~hard:true ~source:(Printf.sprintf "max-load %dcr" cap) (Max_load cap) ]
  | None -> [])
  @ [
      make ~source:"no-clash" (No_clash (Filter.All []));
      make ~source:"prefer lecture > lab > exercises" (Prefer default_prefer);
      make ~hard:true ~source:"prereqs-met" Prereqs_met;
      make ~hard:true ~source:"offered" Offered;
      make ~source:"recommended-met" Recommended_met;
    ]
  @ List.map of_degree_rule degree_rules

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

let make_problem (r : t) code text =
  if r.hard then Check.blocking code text else Check.advisory code text

let ok_eval ?(detail = "ok") ?(breakdown = []) rule =
  { rule; status = Satisfied; violators = []; detail; problems = []; breakdown }

let eval_prereq_edges ~equivs ~kind ~verb (g : Prereq.t) (assumed : Code.Set.t)
    (cs : Course.t list) (r : t) =
  let sev_status = if r.hard then Violated else Advisory in
  let idx = Plan.index cs in
  let unmet =
    List.filter
      (fun (e : Prereq.edge) -> e.kind = kind && not (Check.met ~equivs idx assumed e))
      g
  in
  let problems =
    List.map
      (fun (e : Prereq.edge) ->
        let where =
          String.concat ", " (List.map (Check.where ~equivs idx assumed) e.before)
        in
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
      breakdown = [];
    }

let eval_target_ects ~categories ~grades (cs : Course.t list) (r : t) pat =
  let sev_status = if r.hard then Violated else Advisory in
  let placed = Plan.placed ~grades cs in
  let targeted =
    Category.matching categories pat
    |> List.filter (fun (c : Category.t) -> Option.is_some c.target_ects)
  in
  let checks =
    List.map
      (fun (cat : Category.t) ->
        let need = Option.get cat.target_ects in
        let have =
          Plan.ects (List.filter (fun x -> Category.equal x.counts cat) placed)
        in
        let ok = have >= need in
        let detail =
          if ok then Printf.sprintf "%d/%d" have need
          else Printf.sprintf "%d/%d (-%d)" have need (need - have)
        in
        { cat; is_avg = false; ok; detail })
      targeted
  in
  let failing = List.filter (fun c -> not c.ok) checks in
  if failing = [] then
    ok_eval ~breakdown:checks
      ~detail:(Printf.sprintf "ok (%d/%d)" (List.length checks) (List.length checks))
      r
  else
    let summary =
      failing
      |> List.filteri (fun i _ -> i < 3)
      |> List.map (fun c -> Printf.sprintf "%s %s" (Category.name c.cat.id) c.detail)
      |> String.concat ", "
    in
    let extra =
      if List.length failing > 3 then Printf.sprintf " +%d" (List.length failing - 3) else ""
    in
    {
      rule = r;
      status = sev_status;
      violators = [];
      detail = summary ^ extra;
      problems = [];
      breakdown = checks;
    }

let eval_wildcard_avg ~categories ~grades (cs : Course.t list) (r : t) op limit pat =
  let sev_status = if r.hard then Violated else Advisory in
  let cats = Category.matching categories pat in
  let need_s = Rules.op_prefix op ^ Grade.show_gpa limit in
  let checks, viols =
    List.fold_left
      (fun (acc_c, acc_v) (cat : Category.t) ->
        let in_cat = List.filter (fun x -> counted x && Category.equal x.counts cat) cs in
        match Grade.weighted_avg grades in_cat with
        | None -> (acc_c, acc_v)
        | Some avg ->
            let ok = Filter.compare_float op avg limit in
            let detail = Printf.sprintf "%s/%s" (Grade.show_avg avg) need_s in
            let bad =
              if ok then []
              else
                in_cat
                |> List.filter (fun x ->
                    match Code.Map.find_opt (code x) grades with
                    | Some g -> not (Filter.compare_float op (Grade.value g) limit)
                    | None -> false)
                |> List.map code
            in
            ({ cat; is_avg = true; ok; detail } :: acc_c, bad @ acc_v))
      ([], []) cats
  in
  let checks = List.rev checks in
  let violators = List.sort_uniq Code.compare viols in
  let failing = List.filter (fun c -> not c.ok) checks in
  if checks = [] then ok_eval ~detail:"ok (no grades)" r
  else if failing = [] then
    let summary =
      checks
      |> List.map (fun c -> Printf.sprintf "%s:%s" (Category.leaf c.cat.id) c.detail)
      |> String.concat " "
    in
    ok_eval ~breakdown:checks ~detail:("ok (" ^ summary ^ ")") r
  else
    let summary =
      failing
      |> List.map (fun c -> Printf.sprintf "%s %s" (Category.name c.cat.id) c.detail)
      |> String.concat ", "
    in
    {
      rule = r;
      status = sev_status;
      violators;
      detail = summary;
      problems = [];
      breakdown = checks;
    }

let evaluate ?(categories = []) ?(grades = Code.Map.empty) ?(equivs = Code.Map.empty)
    (p : Profile.t) (g : Prereq.t) (assumed : Code.Set.t) (cs : Course.t list)
    (proj : Schedule.result) (r : t) =
  if not r.enabled then
    { rule = r; status = Disabled; violators = []; detail = "off"; problems = []; breakdown = [] }
  else
    let sev_status = if r.hard then Violated else Advisory in
    let unique_codes xs = List.sort_uniq Code.compare xs in
    match r.spec with
    | Forall pred ->
        let idx = Plan.index cs in
        let bad =
          List.filter
            (fun x -> counted x && not (Filter.matches ~idx ~grades p pred x))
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
            breakdown = [];
          }
    | Max_load cap -> (
        let loads =
          Profile.future p |> List.map (fun t -> (t, Plan.sem_ects ~grades cs t))
        in
        match loads with
        | [] -> ok_eval ~detail:"ok (no future semesters)" r
        | first :: rest ->
            let over = List.filter (fun (_, n) -> n > cap) loads in
            let peak_t, peak_n =
              List.fold_left
                (fun (bt, bn) (t, n) -> if n > bn then (t, n) else (bt, bn))
                first rest
            in
            if over = [] then
              ok_eval
                ~detail:
                  (Printf.sprintf "ok (peak %d/%d %s)" peak_n cap
                     (Profile.short_tag p peak_t))
                r
            else
              let violators =
                over
                |> List.concat_map (fun (t, _) ->
                    Plan.in_sem cs t |> List.filter (Plan.earned ~grades cs) |> List.map code)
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
                breakdown = [];
              })
    | No_clash pred ->
        let idx = Plan.index cs in
        let relevant = clash_relevant p idx pred in
        let spans_by_sem =
          Profile.span p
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
          List.filter_map
            (fun (t, (sp : Week.clash_span)) ->
              match sp.codes with
              | [] -> None
              | primary :: others ->
                  let others_s =
                    others |> List.map Code.to_string |> String.concat " × "
                  in
                  Some
                    (make_problem r primary
                       (Printf.sprintf "%s %s %d–%d clashes with %s"
                          (Profile.short_tag p t) (Slot.day_name sp.day) sp.start sp.stop
                          others_s)))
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
            breakdown = [];
          }
    | Prefer ps ->
        ok_eval ~detail:("override order: " ^ String.concat " > " (List.map Filter.to_infix ps)) r
    | Prereqs_met -> eval_prereq_edges ~equivs ~kind:Required ~verb:"needs" g assumed cs r
    | Recommended_met ->
        eval_prereq_edges ~equivs ~kind:Recommended ~verb:"should take" g assumed cs r
    | Offered ->
        let raw = Check.placement p cs in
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
            breakdown = [];
          }
    | Degree_rule spec -> (
        match spec with
        | Rules.Target_ects (Filter.Cat pat) ->
            eval_target_ects ~categories ~grades cs r pat
        | Rules.Target_ects _ -> ok_eval ~detail:"ok" r
        | Rules.Avg { op; limit; filter = Filter.Cat pat }
          when Category.has_wildcard pat ->
            eval_wildcard_avg ~categories ~grades cs r op limit pat
        | Rules.Avg { op; limit; filter } -> (
            match Rules.have_avg ~grades p cs filter with
            | None -> ok_eval ~detail:"ok (no grades)" r
            | Some have ->
                let ok = Filter.compare_float op have limit in
                let idx = Plan.index cs in
                let violators =
                  if ok then []
                  else
                    cs
                    |> List.filter (fun x ->
                        counted x && Filter.matches ~idx ~grades p filter x
                        &&
                        match Code.Map.find_opt (code x) grades with
                        | Some gr -> not (Filter.compare_float op (Grade.value gr) limit)
                        | None -> false)
                    |> List.map code |> unique_codes
                in
                let detail =
                  Printf.sprintf "%s/%s%s" (Grade.show_avg have) (Rules.op_prefix op)
                    (Grade.show_gpa limit)
                in
                let breakdown =
                  match filter with
                  | Filter.Cat pat when not (Category.has_wildcard pat) ->
                      Category.matching categories pat
                      |> List.map (fun cat -> { cat; is_avg = true; ok; detail })
                  | _ -> []
                in
                {
                  rule = r;
                  status = (if ok then Satisfied else sev_status);
                  violators;
                  detail;
                  problems = [];
                  breakdown;
                })
        | (Rules.Ects { op; limit; filter } | Rules.Distinct { op; limit; filter })
          as int_spec ->
            let have = Rules.have_int ~grades p cs int_spec in
            let ok = Filter.compare_val op have limit in
            let idx = Plan.index cs in
            let violators =
              match (ok, op) with
              | false, (Filter.Le | Filter.Lt) ->
                  Plan.placed ~grades cs
                  |> List.filter (Filter.matches ~idx ~grades p filter)
                  |> List.map code |> unique_codes
              | _ -> []
            in
            let delta =
              if ok then ""
              else
                match op with
                | Filter.Ge | Filter.Gt -> Printf.sprintf " (-%d)" (max 0 (limit - have))
                | Filter.Le | Filter.Lt -> Printf.sprintf " (+%d)" (max 0 (have - limit))
                | Filter.Eq ->
                    if have < limit then Printf.sprintf " (-%d)" (limit - have)
                    else Printf.sprintf " (+%d)" (have - limit)
            in
            let detail =
              Printf.sprintf "%d/%s%d%s" have (Rules.op_prefix op) limit delta
            in
            let breakdown =
              match int_spec with
              | Rules.Ects { filter = Filter.Cat pat; _ }
                when not (Category.has_wildcard pat) ->
                  Category.matching categories pat
                  |> List.map (fun cat -> { cat; is_avg = false; ok; detail })
              | _ -> []
            in
            {
              rule = r;
              status = (if ok then Satisfied else sev_status);
              violators;
              detail;
              problems = [];
              breakdown;
            })

let violator_filter (ev : eval) =
  match ev.rule.spec with
  | Degree_rule spec ->
      let f = Rules.filter_of_spec spec in
      (Filter.to_infix f, f)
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
