(* A plan = an initial state + a log of edits, replayed in order. *)

type state = {
  courses : Course.t list;
  ratings : float Code.Map.t;
  constraints : Plan_constraint.t list;
  program : Program.t;
  timeline : Profile.timeline;
}

type t =
  | Set of Code.t * Course.choice  (** choose a course, or not *)
  | Rate of Code.t * float option  (** rate it 1-3, or clear the rating *)
  | Batch of (Code.t * Course.choice) list  (** atomic bulk change; undone in one step *)
  | Set_constraints of Plan_constraint.t list  (** replace the unified constraint list *)
  | Set_program of Program.t  (** switch active bachelor/master/minor section *)
  | Set_timeline of Profile.timeline  (** adjust BA1 / MA1 / now / horizon semesters *)

let set_choice c choice courses =
  List.map
    (fun (x : Course.t) ->
      if Code.equal (Course.code x) c then
        { x with choice; place = Course.unprojected choice }
      else x)
    courses

let apply st = function
  | Set (c, choice) -> { st with courses = set_choice c choice st.courses }
  | Batch pairs ->
      let courses =
        List.fold_left (fun cs (c, choice) -> set_choice c choice cs) st.courses pairs
      in
      { st with courses }
  | Rate (c, Some r) -> { st with ratings = Code.Map.add c r st.ratings }
  | Rate (c, None) -> { st with ratings = Code.Map.remove c st.ratings }
  | Set_constraints constraints -> { st with constraints }
  | Set_program program -> { st with program }
  | Set_timeline timeline -> { st with timeline }

let replay initial edits = List.fold_left apply initial edits

(* flatten batches and deduplicate edits to the minimal persisted log *)
let compact initial edits =
  let flat =
    List.concat_map
      (function
        | Batch pairs -> List.map (fun (c, ch) -> Set (c, ch)) pairs
        | e -> [ e ])
      edits
  in
  let key = function
    | Set (c, _) -> `Course (0, c)
    | Rate (c, _) -> `Course (1, c)
    | Set_constraints _ -> `Constraints
    | Set_program _ -> `Program
    | Set_timeline _ -> `Timeline
    | Batch _ -> assert false (* expanded above *)
  in
  let is_noop = function
    | Set (c, choice) ->
        List.exists
          (fun (x : Course.t) -> Code.equal (Course.code x) c && x.choice = choice)
          initial.courses
    | Rate (c, r) -> Code.Map.find_opt c initial.ratings = r
    | Set_constraints rs -> rs = initial.constraints
    | Set_program p -> p = initial.program
    | Set_timeline tl -> tl = initial.timeline
    | Batch [] -> true
    | Batch _ -> false
  in
  List.fold_left
    (fun acc e -> List.filter (fun e' -> key e' <> key e) acc @ [ e ])
    [] flat
  |> List.filter (fun e -> not (is_noop e))
