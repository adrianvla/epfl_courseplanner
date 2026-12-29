(* Degree requirements as data: each rule measures the plan and compares to a bound.
   The measures are a small language with an evaluator. *)
open Course

type measure =
  | Ects of Filter.t
  | Distinct of Filter.t  (** number of different categories *)

type bound = At_least of int | At_most of int
type t = { what : string; section : string; bound : bound; measure : measure }

let have p cs r =
  let these f = List.filter (Filter.matches p f) (Plan.placed cs) in
  match r.measure with
  | Ects f -> Plan.ects (these f)
  | Distinct f ->
      List.length (List.sort_uniq compare (List.map (fun x -> x.counts.id) (these f)))

let need r =
  match r.bound with
  | At_least n | At_most n -> n

let ok p cs r =
  let h = have p cs r in
  match r.bound with
  | At_least n -> h >= n
  | At_most n -> h <= n

let failing p rules cs = List.filter (fun r -> not (ok p cs r)) rules

(* section names in the order they first appear *)
let sections rules =
  List.fold_left
    (fun acc r -> if List.mem r.section acc then acc else acc @ [ r.section ])
    [] rules
