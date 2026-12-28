(* EPFL requirements, as data: each rule measures a plan and compares to a bound. *)
open Course

type t = { what : string; need : int; have : Course.t list -> int; at_most : bool }

let at_least what need have = { what; need; have; at_most = false }
let at_most what need have = { what; need; have; at_most = true }
let is b x = x.bucket = b
let where = Plan.where

let core_areas cs =
  Plan.placed cs
  |> List.filter_map (fun x ->
      match x.bucket with
      | Ma (Core ar) when x.ects = 8 -> Some ar
      | _ -> None)
  |> List.sort_uniq compare |> List.length

let entered_before_finishing x =
  (not (is_ma x))
  &&
  match x.slot with
  | Some t -> Sem.is_master t
  | None -> false

let bachelor =
  [
    at_least "Block A" 22 (where (is (Bach BlockA)));
    at_least "Block B" 24 (where (is (Bach BlockB)));
    at_least "Block C" 22 (where (is (Bach BlockC)));
    at_least "Options" 36 (where (is (Bach Option)));
    at_least "Project" 8 (where (is (Bach Project)));
    at_least "SHS" 8 (where (is (Bach Shs)));
    at_most "Missing at entry" 10 (where entered_before_finishing);
  ]

let master =
  [
    at_least "Core, 8 ECTS" 32
      (where (fun x ->
           match x.bucket with
           | Ma (Core _) -> true
           | _ -> false));
    at_least "Core areas" 4 core_areas;
    at_least "Minor" 30 (where (is (Ma Minor)));
    at_least "Minor + options" 40 (where (fun x -> is (Ma Minor) x || is (Ma MaOption) x));
    at_least "Research" 12 (where (is (Ma Research)));
    at_least "SHS" 6 (where (is (Ma ShsMa)));
    at_least "Thesis" 30 (where (is (Ma Thesis)));
    at_least "Total" 120 (where is_ma);
  ]

let all = bachelor @ master

let ok cs r =
  let h = r.have cs in
  if r.at_most then h <= r.need else h >= r.need

let failing cs = List.filter (fun r -> not (ok cs r)) all
