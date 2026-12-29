(* Degree requirements as pure measure comparisons over the shared Filter.comparison
   algebra (`=`, `<`, `<=`, `>`, `>=`) — zero bespoke direction types:
   - [Ects] / [Distinct]: exact [int] comparisons (e.g. `ects ma/core/* >= 32`).
   - [Target_ects]: self-declared category ECTS targets (`ects * >= target`).
   - [Avg]: continuous [float] GPA comparisons (e.g. `avg ba/block/* >= 4.0`). *)
open Course

type spec =
  | Ects of { filter : Filter.t; op : Filter.comparison; limit : int }
  | Distinct of { filter : Filter.t; op : Filter.comparison; limit : int }
  | Target_ects of Filter.t
  | Avg of { filter : Filter.t; op : Filter.comparison; limit : float }

type t = { what : string; section : string; spec : spec }

let filter_of_spec = function
  | Ects { filter; _ }
  | Distinct { filter; _ }
  | Target_ects filter
  | Avg { filter; _ } -> filter

let op_prefix = function
  | Filter.Ge -> ""
  | Filter.Le -> "≤"
  | Filter.Lt -> "<"
  | Filter.Gt -> ">"
  | Filter.Eq -> "="

let count_matching ?(grades = Code.Map.empty) p cs filter =
  let idx = Plan.index cs in
  List.filter (Filter.matches ~idx ~grades p filter) (Plan.placed ~grades cs)

let have_int ?(grades = Code.Map.empty) p cs = function
  | Ects { filter; _ } -> Plan.ects (count_matching ~grades p cs filter)
  | Distinct { filter; _ } ->
      count_matching ~grades p cs filter
      |> List.map (fun x -> x.counts.id)
      |> List.sort_uniq compare |> List.length
  | Target_ects _ | Avg _ -> 0

let have_avg ?(grades = Code.Map.empty) p cs filter =
  let idx = Plan.index cs in
  cs
  |> List.filter (fun x -> counted x && Filter.matches ~idx ~grades p filter x)
  |> Grade.weighted_avg grades

let ok ?(grades = Code.Map.empty) p cs r =
  match r.spec with
  | Ects { op; limit; _ } | Distinct { op; limit; _ } ->
      Filter.compare_val op (have_int ~grades p cs r.spec) limit
  | Target_ects _ -> true
  | Avg { op; limit; filter } -> (
      match have_avg ~grades p cs filter with
      | None -> true
      | Some avg -> Filter.compare_float op avg limit)

let failing ?(grades = Code.Map.empty) p rules cs =
  List.filter (fun r -> not (ok ~grades p cs r)) rules

let sections rules =
  List.fold_left
    (fun acc r -> if List.mem r.section acc then acc else acc @ [ r.section ])
    [] rules
