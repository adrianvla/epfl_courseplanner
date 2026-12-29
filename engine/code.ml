type t = string

let is_upper c = c >= 'A' && c <= 'Z'
let is_digit c = c >= '0' && c <= '9'
let is_lower c = c >= 'a' && c <= 'z'

(* PART(-PART)* with an optional lowercase variant letter at the end; parts are A-Z0-9 *)
let of_string s =
  let n = String.length s in
  let body = if n > 1 && is_lower s.[n - 1] then String.sub s 0 (n - 1) else s in
  let parts = String.split_on_char '-' body in
  let part_ok p = p <> "" && String.for_all (fun c -> is_upper c || is_digit c) p in
  if n > 0 && is_upper s.[0] && List.for_all part_ok parts then Ok s
  else Error (Printf.sprintf "%S is not a course code (like CS-302 or MATH-203d)" s)

let to_string s = s
let compare = String.compare
let equal = String.equal

let is_epfl s =
  match String.split_on_char '-' s with
  | [ prefix; num ] ->
      String.length num >= 3
      && String.for_all is_upper prefix
      && String.for_all is_digit (String.sub num 0 3)
  | _ -> false

module Map = Map.Make (String)
module Set = Set.Make (String)
