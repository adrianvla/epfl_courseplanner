(* A course note is free text, possibly several lines. One-line places (the detail line,
   the report, the "to check" list) show its first line and say how much more there is. *)

let lines s = String.split_on_char '\n' s

let headline s =
  match List.filter (fun l -> String.trim l <> "") (lines s) with
  | [] -> ""
  | h :: _ -> String.trim h

(* non-empty lines after the headline *)
let more s = max 0 (List.length (List.filter (fun l -> String.trim l <> "") (lines s)) - 1)

let summary s =
  match more s with
  | 0 -> headline s
  | n -> Printf.sprintf "%s (+%d line%s)" (headline s) n (if n = 1 then "" else "s")
