(* A plan = an initial state + a log of edits, replayed in order. *)

type attempt = { sem : Sem.t; grade : Grade.t }

type state = {
  courses : Course.t list;
  ratings : float Code.Map.t;
  grades : Grade.t Code.Map.t;  (** Exam (0.25-step) or Gpa (exact continuous) *)
  categories : Category.id Code.Map.t;  (** explicit "where it counts" overrides (e.g. hors-plan) *)
  notes : string Code.Map.t;  (** per-course notes (`?` badge), editable in TUI with `n` *)
  attempts : attempt list Code.Map.t;  (** recorded past attempts for retaken courses *)
  equivs : Equiv.t list;  (** section-transfer / exchange / prior-credit equivalences *)
  constraints : Plan_constraint.t list;
  program : Program.t;
  timeline : Profile.timeline;
}

type t =
  | Set of Code.t * Course.choice
  | Rate of Code.t * float option
  | Grade of Code.t * Grade.t option
  | Set_category of Code.t * Category.id option
  | Note of Code.t * string option
  | Record_attempt of Code.t * attempt
  | Set_equivs of Equiv.t list
  | Batch of (Code.t * Course.choice) list
  | Set_constraints of Plan_constraint.t list
  | Set_program of Program.t
  | Set_timeline of Profile.timeline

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
  | Grade (c, Some g) -> { st with grades = Code.Map.add c g st.grades }
  | Grade (c, None) -> { st with grades = Code.Map.remove c st.grades }
  | Set_category (c, Some id) -> { st with categories = Code.Map.add c id st.categories }
  | Set_category (c, None) -> { st with categories = Code.Map.remove c st.categories }
  | Note (c, Some text) -> { st with notes = Code.Map.add c text st.notes }
  | Note (c, None) -> { st with notes = Code.Map.remove c st.notes }
  | Record_attempt (c, att) ->
      let prev = Option.value ~default:[] (Code.Map.find_opt c st.attempts) in
      let next = if List.mem att prev then prev else prev @ [ att ] in
      { st with attempts = Code.Map.add c next st.attempts }
  | Set_equivs equivs -> { st with equivs }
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
    | Grade (c, _) -> `Course (2, c)
    | Set_category (c, _) -> `Course (3, c)
    | Note (c, _) -> `Course (4, c)
    | Record_attempt (c, a) -> `Attempt (c, a)
    | Set_equivs _ -> `Equivs
    | Set_constraints _ -> `Constraints
    | Set_program _ -> `Program
    | Set_timeline _ -> `Timeline
    | Batch _ -> assert false
  in
  let is_noop = function
    | Set (c, choice) ->
        List.exists
          (fun (x : Course.t) -> Code.equal (Course.code x) c && x.choice = choice)
          initial.courses
    | Rate (c, r) -> Code.Map.find_opt c initial.ratings = r
    | Grade (c, g) -> Code.Map.find_opt c initial.grades = g
    | Set_category (c, id) -> Code.Map.find_opt c initial.categories = id
    | Note (c, n) -> Code.Map.find_opt c initial.notes = n
    | Record_attempt (c, a) ->
        List.mem a (Option.value ~default:[] (Code.Map.find_opt c initial.attempts))
    | Set_equivs eqs -> eqs = initial.equivs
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
