(* Semesters: a year and a season, written A26 (autumn 2026) and S27 (spring 2027). *)

type season = Autumn | Spring
type t = { year : int; season : season }

let index t =
  let half =
    match t.season with
    | Spring -> 0
    | Autumn -> 1
  in
  (2 * t.year) + half

let of_index i = { year = i / 2; season = (if i mod 2 = 0 then Spring else Autumn) }
let compare a b = compare (index a) (index b)
let next t = of_index (index t + 1)

let range lo hi =
  List.init (max 0 (index hi - index lo + 1)) (fun k -> of_index (index lo + k))

(* an academic year starts in autumn: A26 and S27 are both 2026(-27) *)
let academic_year t =
  match t.season with
  | Autumn -> t.year
  | Spring -> t.year - 1

let season_name t =
  match t.season with
  | Autumn -> "autumn"
  | Spring -> "spring"

let to_string t =
  Printf.sprintf "%c%02d"
    (match t.season with
    | Autumn -> 'A'
    | Spring -> 'S')
    (t.year mod 100)

let of_string s =
  let bad () = Error (Printf.sprintf "%S is not a semester (like A26 or S27)" s) in
  if String.length s <> 3 then bad ()
  else
    match (s.[0], int_of_string_opt (String.sub s 1 2)) with
    | 'A', Some yy -> Ok { year = 2000 + yy; season = Autumn }
    | 'S', Some yy -> Ok { year = 2000 + yy; season = Spring }
    | _ -> bad ()
