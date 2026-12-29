(* Degree requirements as data: each rule measures the plan and compares to a bound.
   The measures are a small language with an evaluator. *)
open Course

type filter =
  | Is of Category.id
  | Group of string
  | Level of Category.level
  | In_master  (** placed in a master semester *)
  | All of filter list
  | Any of filter list
  | Not of filter

type measure =
  | Ects of filter
  | Distinct of filter  (** number of different categories *)

type bound = At_least of int | At_most of int
type t = { what : string; section : string; bound : bound; measure : measure }

let rec matches p f x =
  match f with
  | Is id -> x.counts.id = id
  | Group g -> x.counts.group = Some g
  | Level l -> x.counts.level = l
  | In_master -> Option.fold ~none:false ~some:(Profile.is_master p) (slot x)
  | All fs -> List.for_all (fun f -> matches p f x) fs
  | Any fs -> List.exists (fun f -> matches p f x) fs
  | Not f -> not (matches p f x)

let have p cs r =
  let these f = List.filter (matches p f) (Plan.placed cs) in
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
