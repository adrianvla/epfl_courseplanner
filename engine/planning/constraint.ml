(* Formal constraints that the scheduler and degree rules work against, as pure data.
   Each constraint has a hard/soft kind, a concise mathematical/logical formula,
   its current satisfaction status, and a human-readable explanation. *)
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

let offer_formula (o : Offer.t) =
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
  Printf.sprintf "season(t) ∈ %s%s" seasons cadence

let course_constraints (w : World.t) (idx : Course.t Code.Map.t) (cs : Course.t list)
    (x : Course.t) =
  let p = w.profile in
  let c = code x in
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
          | ts ->
              ( "eligible: " ^ String.concat ", " (List.map (sem_tag p) ts),
                Satisfied ))
    in
    { kind = Hard; name = "Offering"; formula = offer_formula x.info.offer; detail; status }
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
          formula = Printf.sprintf "t ≥ %s (master)" (sem_tag p p.master_start);
          detail;
          status;
        };
      ]
  in
  (* 3. Category earliest-semester constraint, if any *)
  let category_start =
    match x.counts.not_before with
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
              Printf.sprintf "t ≥ %s (%s)" (sem_tag p first) (Category.name x.counts.id);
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
          formula = Printf.sprintf "count(%s, t) ≤ 1" cat;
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
        let formula = Printf.sprintf "sem(%s) < t" alts in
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
          | Some b ->
              ( Printf.sprintf "%s (%s)" (Code.to_string b) (short_where b),
                Satisfied )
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
  (* 6. Semester ECTS cap constraint *)
  let cap =
    let detail, status =
      match cur with
      | Some t ->
          let n = Plan.sem_ects cs t in
          if n > p.max_load then
            (Printf.sprintf "%s has %d/%d (%d over)" (sem_tag p t) n p.max_load (n - p.max_load), Violated)
          else
            (Printf.sprintf "%s has %d/%d (%d free)" (sem_tag p t) n p.max_load (p.max_load - n), Satisfied)
      | None -> (Printf.sprintf "cap %d ECTS/semester" p.max_load, Satisfied)
    in
    {
      kind = Hard;
      name = "Load cap";
      formula = Printf.sprintf "∑ ECTS(t) ≤ %d" p.max_load;
      detail;
      status;
    }
  in
  (offering :: master) @ category_start @ exclusive @ prereqs @ [ cap ]

let plan_constraints (w : World.t) (cs : Course.t list) (proj : Schedule.result)
    (problems : Check.problem list) =
  let p = w.profile in
  let future = Profile.future p in
  (* 1. Global semester cap invariant *)
  let loads = List.map (fun t -> (t, Plan.sem_ects cs t)) future in
  let over = List.filter (fun (_, n) -> n > p.max_load) loads in
  let peak_t, peak_n =
    List.fold_left
      (fun (bt, bn) (t, n) -> if n > bn then (t, n) else (bt, bn))
      (List.hd future, 0) loads
  in
  let cap =
    {
      kind = Hard;
      name = "Load cap";
      formula = Printf.sprintf "∀ t ∈ future: ECTS(t) ≤ %d" p.max_load;
      detail =
        (match over with
        | [] -> Printf.sprintf "all ok (peak %d/%d in %s)" peak_n p.max_load (sem_tag p peak_t)
        | xs ->
            "exceeded in "
            ^ String.concat ", "
                (List.map (fun (t, n) -> Printf.sprintf "%s=%d" (sem_tag p t) n) xs));
      status = (if over = [] then Satisfied else Violated);
    }
  in
  (* 2. Global required prereqs & placement *)
  let blocking = Check.blocking_only problems in
  let advisory = List.filter (fun (pr : Check.problem) -> pr.severity = Advisory) problems in
  let unplaced = proj.unplaced in
  let placement =
    {
      kind = Hard;
      name = "Validity";
      formula = "∀ c chosen: placed(c) ∧ offered ∧ reqs met";
      detail =
        (if blocking = [] && unplaced = [] then "no blocking issues"
         else
           Printf.sprintf "%d blocking issue%s" (List.length blocking)
             (if List.length blocking = 1 then "" else "s"));
      status = (if blocking = [] && unplaced = [] then Satisfied else Violated);
    }
  in
  (* 3. Degree rules *)
  let failing = Rules.failing p w.rules cs in
  let total_rules = List.length w.rules in
  let rules =
    {
      kind = Hard;
      name = "Degree";
      formula = "∀ r ∈ rules: measure(r) ⊧ bound(r)";
      detail =
        (if failing = [] then Printf.sprintf "%d/%d rules satisfied" total_rules total_rules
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
      formula = "∀ rec (a → b): sem(a) < sem(b) ∧ sure offer";
      detail =
        (if advisory = [] then "none"
         else
           Printf.sprintf "%d warning%s" (List.length advisory)
             (if List.length advisory = 1 then "" else "s"));
      status = (if advisory = [] then Satisfied else Advisory);
    }
  in
  [ cap; placement; rules; soft ]
