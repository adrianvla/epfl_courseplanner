(* A plan = an initial state + a log of edits, replayed in order. *)

type state = { courses : Course.t list; ratings : float Code.Map.t }

type t =
  | Set of Code.t * Course.choice  (** choose a course, or not *)
  | Rate of Code.t * float option  (** rate it 1-3, or clear the rating *)

let apply st = function
  | Set (c, choice) ->
      let set (x : Course.t) =
        if Code.equal (Course.code x) c then
          { x with choice; place = Course.unprojected choice }
        else x
      in
      { st with courses = List.map set st.courses }
  | Rate (c, Some r) -> { st with ratings = Code.Map.add c r st.ratings }
  | Rate (c, None) -> { st with ratings = Code.Map.remove c st.ratings }

let replay initial edits = List.fold_left apply initial edits

(* shortest log with the same effect: the last edit per (kind, course), minus no-ops *)
let compact initial edits =
  let key = function
    | Set (c, _) -> (0, c)
    | Rate (c, _) -> (1, c)
  in
  let is_noop = function
    | Set (c, choice) ->
        List.exists
          (fun (x : Course.t) -> Code.equal (Course.code x) c && x.choice = choice)
          initial.courses
    | Rate (c, r) -> Code.Map.find_opt c initial.ratings = r
  in
  List.fold_left
    (fun acc e -> List.filter (fun e' -> key e' <> key e) acc @ [ e ])
    [] edits
  |> List.filter (fun e -> not (is_noop e))
