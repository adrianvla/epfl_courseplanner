(* Formal constraints that the scheduler and degree rules work against, as pure data.
   Each constraint has a hard/soft kind, a clear formula with explicit course/semester
   names (never unexplained variables), its current satisfaction status, and a concise
   explanation. *)
open Course

type kind = Hard | Soft
type status = Satisfied | Advisory | Violated

type t = {
  kind : kind;
  name : string;
  formula : string;
  detail : string;
  status : status;
}

let sem_tag p t = Profile.short_tag p t
let sem_full p t = Printf.sprintf "%s %s" (Profile.tag p t) (Sem.to_string t)

let offer_formula cname (o : Offer.t) =
  let seasons =
    match o.seasons with
    | [ Sem.Autumn ] -> "Autumn"
    | [ Sem.Spring ] -> "Spring"
    | _ -> "Autumn ∪ Spring"
  in
  let cadence =
    match o.years with
    | Offer.Every -> ""
    | Offer.Biennial (Some y) -> Printf.sprintf ", biennial (%d)" y
    | Offer.Biennial None -> ", biennial"
    | Offer.Not_given_in ys ->
        Printf.sprintf ", excl. %s" (String.concat "/" (List.map string_of_int ys))
  in
  Printf.sprintf "sem(%s) ∈ %s%s" cname seasons cadence

let course_constraints (w : World.t) (idx : Course.t Code.Map.t) (cs : Course.t list)
    (x : Course.t) =
  let p = w.profile in
  let c = code x in
  let cname = Code.to_string c in
  let cur = slot x in
  let valid_terms = Schedule.window p x in
  (* 1. Offering constraint *)
  let offering =
    let detail, status =
      match cur with
      | Some t -> (
          match Offer.eval x.info.offer t with
          | Offer.Yes -> (Printf.sprintf "offered in %s" (sem_tag p t), Satisfied)
          | Offer.Unsure -> (Printf.sprintf "%s offering uncertain" (sem_tag p t), Advisory)
          | Offer.No -> (Printf.sprintf "not offered in %s" (sem_tag p t), Violated))
      | None -> (
          match valid_terms with
          | [] -> ("no eligible future term", Violated)
          | ts -> ("eligible: " ^ String.concat ", " (List.map (sem_tag p) ts), Satisfied))
    in
    {
      kind = Hard;
      name = "Offering";
      formula = offer_formula cname x.info.offer;
      detail;
      status;
    }
  in
  (* 2. Master start constraint, if master course *)
  let master =
    if not (is_master x) then []
    else
      let detail, status =
        match cur with
        | Some t when Profile.is_master p t ->
            (Printf.sprintf "%s ≥ %s" (sem_tag p t) (sem_tag p p.master_start), Satisfied)
        | Some t ->
            ( Printf.sprintf "%s is before %s" (sem_tag p t) (sem_tag p p.master_start),
              Violated )
        | None -> (Printf.sprintf "master begins %s" (sem_full p p.master_start), Satisfied)
      in
      [
        {
          kind = Hard;
          name = "Level";
          formula = Printf.sprintf "sem(%s) ≥ %s (master)" cname (sem_tag p p.master_start);
          detail;
          status;
        };
      ]
  in
  (* 3. Category earliest-semester constraint, if any *)
  let category_start =
    match Option.bind x.counts.not_before (Profile.of_tag p) with
    | None -> []
    | Some first ->
        let detail, status =
          match cur with
          | Some t when Sem.index t >= Sem.index first ->
              (Printf.sprintf "%s ≥ %s" (sem_tag p t) (sem_tag p first), Satisfied)
          | Some t ->
              ( Printf.sprintf "%s is before %s" (sem_tag p t) (sem_tag p first),
                Violated )
          | None -> (Printf.sprintf "starts %s" (sem_full p first), Satisfied)
        in
        [
          {
            kind = Hard;
            name = "Category";
            formula =
              Printf.sprintf "sem(%s) ≥ %s (%s)" cname (sem_tag p first)
                (Category.name x.counts.id);
            detail;
            status;
          };
        ]
  in
  (* 4. One-per-semester exclusivity, if applicable *)
  let exclusive =
    if not x.counts.one_per_semester then []
    else
      let cat = Category.name x.counts.id in
      let sem_label = Option.fold ~none:"semester" ~some:(sem_tag p) cur in
      let detail, status =
        match cur with
        | None -> ("at most one per semester", Satisfied)
        | Some t -> (
            let peers =
              List.filter
                (fun y ->
                  (not (Code.equal (code y) c))
                  && Category.equal y.counts x.counts
                  && slot y = Some t)
                cs
            in
            match peers with
            | [] -> (Printf.sprintf "only %s course in %s" cat (sem_tag p t), Satisfied)
            | ys ->
                ( Printf.sprintf "clashes in %s with %s" (sem_tag p t)
                    (String.concat ", " (List.map (fun y -> Code.to_string (code y)) ys)),
                  Violated ))
      in
      [
        {
          kind = Hard;
          name = "Exclusive";
          formula = Printf.sprintf "count(%s in %s) ≤ 1" cat sem_label;
          detail;
          status;
        };
      ]
  in
  (* 5. Prerequisite constraints (required = hard, recommended = soft) *)
  let prereqs =
    Prereq.into w.prereqs c
    |> List.filter (fun (e : Prereq.edge) ->
        List.exists (fun b -> Code.Map.mem b idx) e.before)
    |> List.map (fun (e : Prereq.edge) ->
        let kind = if e.kind = Required then Hard else Soft in
        let alts = String.concat " ∨ " (List.map Code.to_string e.before) in
        let formula = Printf.sprintf "sem(%s) < sem(%s)" alts cname in
        let satisfying =
          match Check.taken_at idx c with
          | Some at -> List.find_opt (Check.satisfies idx w.assumed ~at) e.before
          | None ->
              List.find_opt
                (fun b ->
                  Code.Set.mem b w.assumed
                  || (not (Code.Map.mem b idx))
                  || Check.taken_at idx b <> None)
                e.before
        in
        let short_where b =
          if Code.Set.mem b w.assumed then "done before"
          else
            match (Code.Map.find_opt b idx, Check.taken_at idx b) with
            | None, _ -> "external"
            | Some _, None -> "not taken"
            | Some _, Some t -> sem_tag p t ^ " " ^ Sem.to_string t
        in
        let detail, status =
          match satisfying with
          | Some b -> (Printf.sprintf "%s (%s)" (Code.to_string b) (short_where b), Satisfied)
          | None ->
              let missing =
                e.before
                |> List.filter (fun b -> Code.Map.mem b idx)
                |> (fun xs -> if xs = [] then e.before else xs)
                |> List.map (fun b -> Printf.sprintf "%s: %s" (Code.to_string b) (short_where b))
                |> String.concat ", "
              in
              (missing, if kind = Hard then Violated else Advisory)
        in
        {
          kind;
          name = (if kind = Hard then "Prereq" else "Recomm.");
          formula;
          detail;
          status;
        })
  in
  (* 6. Semester ECTS cap constraint (applies to plannable future semesters) *)
  let cap =
    let sem_label = Option.fold ~none:"semester" ~some:(sem_tag p) cur in
    match cur with
    | Some t when not (Profile.is_future p t) ->
        {
          kind = Hard;
          name = "Load cap";
          formula = Printf.sprintf "ECTS(%s) (history — uncapped)" sem_label;
          detail = Printf.sprintf "%s has %d ECTS (already taken)" (sem_tag p t) (Plan.sem_ects cs t);
          status = Satisfied;
        }
    | Some t -> (
        let n = Plan.sem_ects cs t in
        match p.max_load with
        | None ->
            {
              kind = Hard;
              name = "Load cap";
              formula = Printf.sprintf "ECTS(%s) (uncapped)" sem_label;
              detail = Printf.sprintf "%s has %d ECTS (no load cap)" (sem_tag p t) n;
              status = Satisfied;
            }
        | Some cap ->
            let detail, status =
              if n > cap then
                (Printf.sprintf "%s has %d/%d (%d over)" (sem_tag p t) n cap (n - cap), Violated)
              else
                (Printf.sprintf "%s has %d/%d (%d free)" (sem_tag p t) n cap (cap - n), Satisfied)
            in
            {
              kind = Hard;
              name = "Load cap";
              formula = Printf.sprintf "ECTS(%s) ≤ %d" sem_label cap;
              detail;
              status;
            })
    | None -> (
        match p.max_load with
        | None ->
            {
              kind = Hard;
              name = "Load cap";
              formula = "ECTS(semester) (uncapped)";
              detail = "no semester cap active";
              status = Satisfied;
            }
        | Some cap ->
            {
              kind = Hard;
              name = "Load cap";
              formula = Printf.sprintf "ECTS(semester) ≤ %d" cap;
              detail = Printf.sprintf "cap %d ECTS/future semester" cap;
              status = Satisfied;
            })
  in
  (offering :: master) @ category_start @ exclusive @ prereqs @ [ cap ]

let plan_constraints (w : World.t) (cs : Course.t list) (proj : Schedule.result)
    (problems : Check.problem list) =
  let p = w.profile in
  let future = Profile.future p in
  (* 1. Global semester cap invariant *)
  let loads = List.map (fun t -> (t, Plan.sem_ects cs t)) future in
  let peak_t, peak_n =
    List.fold_left
      (fun (bt, bn) (t, n) -> if n > bn then (t, n) else (bt, bn))
      (List.hd future, 0) loads
  in
  let cap =
    match p.max_load with
    | None ->
        {
          kind = Hard;
          name = "Load cap";
          formula = "∀ future sem: ECTS (uncapped)";
          detail = Printf.sprintf "uncapped (peak %d %s)" peak_n (sem_tag p peak_t);
          status = Satisfied;
        }
    | Some limit ->
        let over = List.filter (fun (_, n) -> n > limit) loads in
        {
          kind = Hard;
          name = "Load cap";
          formula = Printf.sprintf "∀ future sem: ECTS ≤ %d" limit;
          detail =
            (match over with
            | [] -> Printf.sprintf "ok (peak %d/%d %s)" peak_n limit (sem_tag p peak_t)
            | xs ->
                "over: "
                ^ String.concat ", "
                    (List.map (fun (t, n) -> Printf.sprintf "%s=%d" (sem_tag p t) n) xs));
          status = (if over = [] then Satisfied else Violated);
        }
  in
  (* 2. Global required prereqs, placement & hard user rules *)
  let blocking = Check.blocking_only problems in
  let advisory = List.filter (fun (pr : Check.problem) -> pr.severity = Advisory) problems in
  let unplaced = proj.unplaced in
  let placement =
    let bad_codes =
      (List.map (fun (pr : Check.problem) -> pr.code) blocking @ unplaced)
      |> List.sort_uniq Code.compare
      |> List.map Code.to_string
    in
    let summary =
      match bad_codes with
      | [] -> "no blocking issues"
      | cs ->
          let shown = List.filteri (fun i _ -> i < 3) cs in
          let extra = List.length cs - List.length shown in
          let tail = if extra > 0 then Printf.sprintf " +%d" extra else "" in
          Printf.sprintf "%d: %s%s" (List.length cs) (String.concat ", " shown) tail
    in
    {
      kind = Hard;
      name = "Validity";
      formula = "∀ course: placed ∧ offered ∧ hard rules";
      detail = summary;
      status = (if bad_codes = [] then Satisfied else Violated);
    }
  in
  (* 3. Degree rules *)
  let failing = Rules.failing p w.rules cs in
  let total_rules = List.length w.rules in
  let rules =
    {
      kind = Hard;
      name = "Degree";
      formula = "∀ degree rule: credits satisfy target";
      detail =
        (if failing = [] then Printf.sprintf "%d/%d rules ok" total_rules total_rules
         else
           Printf.sprintf "%d failing: %s" (List.length failing)
             (String.concat ", " (List.map (fun (r : Rules.t) -> r.what) failing)));
      status = (if failing = [] then Satisfied else Violated);
    }
  in
  (* 4. Soft advisories *)
  let soft =
    {
      kind = Soft;
      name = "Advisories";
      formula = "∀ soft rule & recommended prereq";
      detail =
        (if advisory = [] then "none"
         else Printf.sprintf "%d advisory (! in catalogue)" (List.length advisory));
      status = (if advisory = [] then Satisfied else Advisory);
    }
  in
  [ cap; placement; rules; soft ]
