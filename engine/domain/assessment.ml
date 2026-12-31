(* How a course is graded, as data. The course book gives two things: the exam form
   ("Written (winter session)", "During the semester") and a free-text assessment method,
   from which the scraper extracts weighted parts ("two writing assignments (50%), midterm
   (25%), final exam (25%)"). The raw text is kept, since extraction can miss things. *)

type session = Winter | Summer
type form = Written | Oral | In_semester  (** exam in the session, or graded during term *)
type exam = { form : form; session : session option }

type kind =
  | Final
  | Midterm
  | Oral_exam
  | Essay  (** essays, writing assignments, reports, papers *)
  | Project
  | Presentation
  | Lab
  | Homework
  | Quiz
  | Participation
  | Other

type part = { kind : kind; weight : int option  (** percent of the grade, when stated *) }
type t = { exam : exam option; parts : part list; text : string }

(* one vocabulary for the data file, the filter language and the screen *)
let kinds =
  [
    ("final", Final);
    ("midterm", Midterm);
    ("oral", Oral_exam);
    ("essay", Essay);
    ("project", Project);
    ("presentation", Presentation);
    ("lab", Lab);
    ("homework", Homework);
    ("quiz", Quiz);
    ("participation", Participation);
    ("other", Other);
  ]

let forms = [ ("written", Written); ("oral", Oral); ("semester", In_semester) ]
let sessions = [ ("winter", Winter); ("summer", Summer) ]
let name_of pairs v = fst (List.find (fun (_, v') -> v' = v) pairs)
let kind_name = name_of kinds
let form_name = name_of forms
let session_name = name_of sessions

(* the share of the grade that [k] carries: Some 0 when the course is known not to have it,
   None when unknown (no data, or a part of that kind with no stated weight) *)
let share k t =
  match t.parts with
  | [] -> None
  | parts ->
      let mine = List.filter (fun p -> p.kind = k) parts in
      if List.exists (fun p -> p.weight = None) mine then None
      else Some (List.fold_left (fun a p -> a + Option.value ~default:0 p.weight) 0 mine)

let show_exam e =
  match (e.form, e.session) with
  | In_semester, _ -> "graded during the semester"
  | f, Some s -> Printf.sprintf "%s exam, %s session" (form_name f) (session_name s)
  | f, None -> form_name f ^ " exam"

let show_part p =
  match p.weight with
  | Some w -> Printf.sprintf "%s %d%%" (kind_name p.kind) w
  | None -> kind_name p.kind
