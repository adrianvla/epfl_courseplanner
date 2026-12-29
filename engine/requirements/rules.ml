(* Degree requirements as strictly typed data:
   - Ects_bound / Distinct_bound carry exact [int] limits (never float).
   - Target_ects looks up each matching category's self-declared [target_ects].
   - Avg_bound carries a continuous [float] GPA threshold (1.00..6.00). *)
open Course

type dir = At_least | At_most

type spec =
  | Ects_bound of { dir : dir; limit : int; filter : Filter.t }
  | Distinct_bound of { dir : dir; limit : int; filter : Filter.t }
  | Target_ects of Filter.t
  | Avg_bound of { dir : dir; limit : float; filter : Filter.t }

type t = { what : string; section : string; spec : spec }

let filter_of_spec = function
  | Ects_bound { filter; _ }
  | Distinct_bound { filter; _ }
  | Target_ects filter
  | Avg_bound { filter; _ } -> filter

let check_int dir limit v =
  match dir with
  | At_least -> v >= limit
  | At_most -> v <= limit

let check_float dir limit v =
  match dir with
  | At_least -> v >= limit -. 1e-9
  | At_most -> v <= limit +. 1e-9

let dir_word = function
  | At_least -> "at-least"
  | At_most -> "at-most"

let dir_prefix = function
  | At_least -> ""
  | At_most -> "≤"

let count_matching ?(grades = Code.Map.empty) p cs filter =
  let idx = Plan.index cs in
  List.filter (Filter.matches ~idx ~grades p filter) (Plan.placed ~grades cs)

let have_int ?(grades = Code.Map.empty) p cs = function
  | Ects_bound { filter; _ } -> Plan.ects (count_matching ~grades p cs filter)
  | Distinct_bound { filter; _ } ->
      count_matching ~grades p cs filter
      |> List.map (fun x -> x.counts.id)
      |> List.sort_uniq compare |> List.length
  | Target_ects _ | Avg_bound _ -> 0

let have_avg ?(grades = Code.Map.empty) p cs filter =
  let idx = Plan.index cs in
  cs
  |> List.filter (fun x -> counted x && Filter.matches ~idx ~grades p filter x)
  |> Grade.weighted_avg grades

let ok ?(grades = Code.Map.empty) p cs r =
  match r.spec with
  | Ects_bound { dir; limit; _ } | Distinct_bound { dir; limit; _ } ->
      check_int dir limit (have_int ~grades p cs r.spec)
  | Target_ects _ -> true
  | Avg_bound { dir; limit; filter } -> (
      match have_avg ~grades p cs filter with
      | None -> true
      | Some avg -> check_float dir limit avg)

let failing ?(grades = Code.Map.empty) p rules cs =
  List.filter (fun r -> not (ok ~grades p cs r)) rules

let sections rules =
  List.fold_left
    (fun acc r -> if List.mem r.section acc then acc else acc @ [ r.section ])
    [] rules
