(* A plan = the initial courses + a log of edits, replayed in order. *)
open Course

type t =
  | Move of string * Sem.t option  (** [None] = the bench *)
  | Status of string * status

let update code f = List.map (fun x -> if x.code = code then f x else x)

let apply courses = function
  | Move (code, slot) -> update code (fun x -> { x with slot }) courses
  | Status (code, st) -> update code (fun x -> { x with status = st }) courses

let replay initial edits = List.fold_left apply initial edits

(* shortest log with the same result: the last edit per (kind, course),
   minus edits that just restore the initial value *)
let compact initial edits =
  let key = function
    | Move (c, _) -> ("move", c)
    | Status (c, _) -> ("status", c)
  in
  let original code = List.find (fun x -> x.code = code) initial in
  let is_noop = function
    | Move (c, slot) -> (original c).slot = slot
    | Status (c, st) -> (original c).status = st
  in
  List.fold_left
    (fun acc e -> List.filter (fun e' -> key e' <> key e) acc @ [ e ])
    [] edits
  |> List.filter (fun e -> not (is_noop e))

(* the log as an OCaml file, for data/edits.ml *)
let to_source = function
  | Move (c, None) -> Printf.sprintf "Move (%S, None)" c
  | Move (c, Some t) -> Printf.sprintf "Move (%S, Some %s)" c (Sem.to_source t)
  | Status (c, st) -> Printf.sprintf "Status (%S, %s)" c (status_source st)

let file_contents initial edits =
  let lines = List.map (fun e -> "  " ^ to_source e ^ ";\n") (compact initial edits) in
  String.concat ""
    ([
       "(* written by the tui on every change; hand edits are fine too *)\n";
       "[@@@warning \"-33\"]\n";
       "open Sem\nopen Course\nopen Edit\n\n";
       "let edits = [\n";
     ]
    @ lines @ [ "]\n" ])
