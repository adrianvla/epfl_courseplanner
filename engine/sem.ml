(* Semesters: a year and a season, totally ordered by [index]. *)

type season = Spring | Autumn
type t = { year : int; season : season }

let a year = { year; season = Autumn }
let s year = { year; season = Spring }

let index t =
  let half =
    match t.season with
    | Spring -> 0
    | Autumn -> 1
  in
  (2 * t.year) + half

let of_index i = { year = i / 2; season = (if i mod 2 = 0 then Spring else Autumn) }
let range lo hi = List.init (index hi - index lo + 1) (fun k -> of_index (index lo + k))

(* the timeline *)
let ba1 = a 2025 (* BA1 = autumn 2025, so now = BA3 *)
let master_start = s 2028 (* BA6 = MA1 *)
let span = range (a 2026) (a 2029) (* shown *)
let future = range (s 2027) (a 2029) (* still plannable *)
let is_master t = index t >= index master_start

(* names *)
let season_name t =
  match t.season with
  | Autumn -> "autumn"
  | Spring -> "spring"

let label t =
  let ba = index t - index ba1 + 1 and ma = index t - index master_start + 1 in
  let tag =
    if ma >= 1 && ba <= 6 then Printf.sprintf "BA%d/MA%d" ba ma
    else if ma >= 1 then Printf.sprintf "MA%d" ma
    else Printf.sprintf "BA%d" ba
  in
  Printf.sprintf "%-7s %s %d" tag (season_name t) t.year

let short t =
  Printf.sprintf "%c%d" (Char.uppercase_ascii (season_name t).[0]) (t.year mod 100)

(* as OCaml source, for the edit log *)
let to_source t = Printf.sprintf "(%c %d)" (season_name t).[0] t.year
