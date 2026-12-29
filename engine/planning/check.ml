(* Everything that can be wrong with a plan, as data.
   Each checker is a function plan -> problem list; [all] is their union. *)
open Course

type severity = Blocking | Advisory  (** Blocking: the plan is invalid *)
type problem = { code : Code.t; severity : severity; text : string }

let blocking code text = { code; severity = Blocking; text }
let advisory code text = { code; severity = Advisory; text }

(* where a course is really taken: placed and counted *)
let taken_at idx c =
  match Code.Map.find_opt c idx with
  | Some x when counted x -> slot x
  | _ -> None

(* a course in a semester where it can't be, or a failed exam *)
let placement p cs =
  cs
  |> List.concat_map (fun x ->
      match (x.place, slot x) with
      | Taken (_, Failed), _ -> [ blocking (code x) "failed (what-if)" ]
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

(* an alternative satisfies an edge when it's taken strictly before, assumed done earlier,
   or outside the catalogue altogether (history from before the plan) *)
let satisfies idx assumed ~at c =
  Code.Set.mem c assumed
  || (not (Code.Map.mem c idx))
  || Option.fold ~none:false ~some:(fun b -> Sem.index b < Sem.index at) (taken_at idx c)

let met idx assumed (e : Prereq.edge) =
  match taken_at idx e.after with
  | None -> true (* the course itself isn't taken: nothing to satisfy *)
  | Some at -> List.exists (satisfies idx assumed ~at) e.before

let where idx assumed c =
  if Code.Set.mem c assumed then "done before"
  else
    match (Code.Map.find_opt c idx, taken_at idx c) with
    | None, _ -> "outside the catalogue"
    | Some _, None -> "not taken"
    | Some _, Some t -> "in " ^ Sem.to_string t

let alternatives (e : Prereq.edge) =
  String.concat " or " (List.map Code.to_string e.before)

let ordering g idx assumed =
  g
  |> List.filter (fun e -> not (met idx assumed e))
  |> List.map (fun (e : Prereq.edge) ->
      let where = String.concat ", " (List.map (where idx assumed) e.before) in
      match e.kind with
      | Required ->
          blocking e.after (Printf.sprintf "needs %s first (%s)" (alternatives e) where)
      | Recommended ->
          advisory e.after
            (Printf.sprintf "should take %s first (%s)" (alternatives e) where))

let all p g assumed cs =
  let idx = Plan.index cs in
  placement p cs @ ordering g idx assumed

let of_course problems c = List.filter (fun pr -> Code.equal pr.code c) problems
let blocking_only problems = List.filter (fun pr -> pr.severity = Blocking) problems

let worst problems =
  if List.exists (fun pr -> pr.severity = Blocking) problems then Some Blocking
  else if problems = [] then None
  else Some Advisory
