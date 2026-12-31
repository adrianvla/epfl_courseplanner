(* A course: catalogue facts (info), what tree category it counts as, your intent (choice),
   and where the scheduler places it (place, derived). Grades live separately in Edit.state
   so both taken courses and future what-if courses can be graded uniformly. *)

type choice =
  | Out  (** not chosen: a candidate *)
  | Want of { sure : bool; pin : Sem.t option }
      (** chosen; sure = counted, else a maybe; pin = fixed semester, else scheduled *)
  | Took of Sem.t  (** history: taken in [Sem.t] *)

type place = Candidate | Planned of Sem.t | Tentative of Sem.t | Taken of Sem.t

type listed = In_bachelor | In_master | In_minor

type plan_ref = {
  kind : listed;
  section : string;  (** EPFL section code from config.sexp *)
  block : string;  (** EPFL study-plan heading, e.g. "Bloc A", "Proped Bloc 1" *)
}

(* what the course book says about a course, beyond scheduling *)
type about = {
  summary : string;
  content : string;
  assessment : Assessment.t option;
}

let no_about = { summary = ""; content = ""; assessment = None }

type info = {
  code : Code.t;
  name : string;
  ects : int;
  listed : listed list;
  plans : plan_ref list;
  offer : Offer.t;
  slots : Slot.t list;
  page : string option;
  about : about;
}

type t = { info : info; counts : Category.t; choice : choice; place : place }

let code x = x.info.code
let ects x = x.info.ects

let unprojected = function
  | Took t -> Taken t
  | Out | Want _ -> Candidate

let make info counts choice = { info; counts; choice; place = unprojected choice }

let slot x =
  match x.place with
  | Candidate -> None
  | Planned t | Tentative t | Taken t -> Some t

let counted x =
  match x.place with
  | Planned _ | Taken _ -> true
  | Candidate | Tentative _ -> false

let chosen x =
  match x.choice with
  | Want _ -> true
  | Out | Took _ -> false

let movable = chosen
let is_master x = x.counts.level = Category.Master

let plan_matches (prog : Program.t) (r : plan_ref) =
  match r.kind with
  | In_bachelor ->
      String.equal r.section prog.bachelor || List.mem r.section prog.shared
  | In_master -> String.equal r.section prog.master
  | In_minor -> prog.minor = Some r.section

let in_program (prog : Program.t) x =
  x.info.plans = [] || List.exists (plan_matches prog) x.info.plans

let choice_label = function
  | Want { sure = true; _ } -> "in"
  | Want { sure = false; _ } -> "maybe"
  | Out -> ""
  | Took _ -> "tkn"

type restriction = Not_offered | Before_category of Sem.t | Before_master

let restriction p x t =
  if Offer.eval x.info.offer t = Offer.No then Some Not_offered
  else
    match Option.bind x.counts.not_before (Profile.of_tag p) with
    | Some first when Sem.index t < Sem.index first -> Some (Before_category first)
    | _ when is_master x && not (Profile.is_master p t) -> Some Before_master
    | _ -> None

let possible p x t = restriction p x t = None

let restriction_text p x = function
  | Not_offered -> "not offered"
  | Before_category first ->
      Category.name x.counts.id ^ " starts " ^ Profile.short_tag p first
  | Before_master ->
      "master starts " ^ Profile.short_tag p (Profile.effective_master_start p)
