(* Everything that can be wrong with a plan, as data.
   Each checker is a function plan -> problem list; [all] is their union. *)
open Course

type severity = Blocking | Advisory
type problem = { code : Code.t; severity : severity; text : string }

let blocking code text = { code; severity = Blocking; text }
let advisory code text = { code; severity = Advisory; text }

(* where a course is really taken: placed and counted *)
let taken_at idx c =
  match Code.Map.find_opt c idx with
  | Some x when counted x -> slot x
  | _ -> None

(* a course in a semester where it can't be *)
let placement p cs =
  cs
  |> List.concat_map (fun x ->
      match (x.place, slot x) with
      | Taken _, _ | _, None -> []
      | _, Some t -> (
          match
            (Offer.eval x.info.offer t, is_master x && not (Profile.is_master p t))
          with
          | Offer.No, _ -> [ blocking (code x) "not given then" ]
          | _, true -> [ blocking (code x) "master course before the master" ]
          | Offer.Unsure, _ ->
              [
                advisory (code x)
                  (Printf.sprintf "not sure it runs in %d-%02d" (Sem.academic_year t)
                     ((Sem.academic_year t + 1) mod 100));
              ]
          | Offer.Yes, _ -> []))

(* uncompensated failing grades (hors-plan never triggers degree-plan problems;
   a past failed uncompensated course earns 0 ECTS and is shown as advisory) *)
let failing_grades (grades : Grade.t Code.Map.t) cs =
  cs
  |> List.filter_map (fun x ->
      if (not (counted x)) || x.counts.level = Category.Extra then None
      else
        match (Code.Map.find_opt (code x) grades, Grade.outcome grades cs x) with
        | Some g, Grade.Failed -> (
            match (x.choice, x.counts.compensated) with
            | Took _, false ->
                Some
                  (advisory (code x)
                     (Printf.sprintf "failed: grade %s (0 ECTS)" (Grade.show g)))
            | _ ->
                Some
                  (blocking (code x)
                     (Printf.sprintf "grade %s < 4.0 (not compensated)" (Grade.show g))))
        | _ -> None)

(* An alternative satisfies an edge when:
   - assumed done before the plan, OR
   - outside the catalogue altogether, OR
   - covered by an equivalence strictly earlier than [at] (`equiv_sems`), OR
   - taken strictly before [at] in the plan. *)
let satisfies ?(equivs = Code.Map.empty) idx assumed ~at c =
  Code.Set.mem c assumed
  || (not (Code.Map.mem c idx))
  || Option.fold ~none:false
       ~some:(fun (_, t) -> Sem.index t < Sem.index at)
       (Code.Map.find_opt c equivs)
  || Option.fold ~none:false ~some:(fun b -> Sem.index b < Sem.index at) (taken_at idx c)

let met ?(equivs = Code.Map.empty) idx assumed (e : Prereq.edge) =
  match taken_at idx e.after with
  | None -> true
  | Some at -> List.exists (satisfies ~equivs idx assumed ~at) e.before

let where ?(equivs = Code.Map.empty) idx assumed c =
  if Code.Set.mem c assumed then "done before"
  else
    match Code.Map.find_opt c equivs with
    | Some (eq_code, t) ->
        Printf.sprintf "via %s (%s)" (Code.to_string eq_code) (Sem.to_string t)
    | None -> (
        match (Code.Map.find_opt c idx, taken_at idx c) with
        | None, _ -> "outside the catalogue"
        | Some _, None -> "not taken"
        | Some _, Some t -> "in " ^ Sem.to_string t)

let alternatives (e : Prereq.edge) =
  String.concat " or " (List.map Code.to_string e.before)

let ordering ?(equivs = Code.Map.empty) g idx assumed =
  g
  |> List.filter (fun e -> not (met ~equivs idx assumed e))
  |> List.map (fun (e : Prereq.edge) ->
      let where = String.concat ", " (List.map (where ~equivs idx assumed) e.before) in
      match e.kind with
      | Required ->
          blocking e.after (Printf.sprintf "needs %s first (%s)" (alternatives e) where)
      | Recommended ->
          advisory e.after
            (Printf.sprintf "should take %s first (%s)" (alternatives e) where))

let all ?(equivs = Code.Map.empty) p g assumed cs =
  let idx = Plan.index cs in
  placement p cs @ ordering ~equivs g idx assumed

let of_course problems c = List.filter (fun pr -> Code.equal pr.code c) problems
let blocking_only problems = List.filter (fun pr -> pr.severity = Blocking) problems

let worst problems =
  if List.exists (fun pr -> pr.severity = Blocking) problems then Some Blocking
  else if problems = [] then None
  else Some Advisory
