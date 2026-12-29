(* A course: catalogue facts (info), what it counts as for you, your choice,
   and where the projection puts it (place, derived). *)

type exam =
  | Passed
  | Pending
  | Failed  (** Pending: exam in January; Failed: a what-if *)

(* intent: the only thing you edit *)
type choice =
  | Out  (** not chosen: a candidate *)
  | Want of { sure : bool; pin : Sem.t option }
      (** chosen; sure = counted, else a maybe; pin = a semester you fixed, else projected
      *)
  | Took of Sem.t * exam  (** history *)

(* where it lands, computed by Schedule; "chosen but in no semester" can't be written *)
type place = Candidate | Planned of Sem.t | Tentative of Sem.t | Taken of Sem.t * exam

type listed =
  | In_bachelor
  | In_master
  | In_minor  (** which kind of study plan lists it *)

type plan_ref = {
  kind : listed;
  section : string;  (** EPFL section code, e.g. SC, IN, NX, SHS *)
  block : string;  (** EPFL study-plan heading, e.g. "Bloc A" *)
}

type info = {
  code : Code.t;
  name : string;
  ects : int;
  listed : listed list;
  plans : plan_ref list;  (** study plans and blocks that list this course *)
  offer : Offer.t;
  slots : Slot.t list;
  page : string option;  (** its course-book page *)
}

type t = { info : info; counts : Category.t; choice : choice; place : place }

let code x = x.info.code
let ects x = x.info.ects

let unprojected = function
  | Took (t, e) -> Taken (t, e)
  | Out | Want _ -> Candidate

let make info counts choice = { info; counts; choice; place = unprojected choice }

let slot x =
  match x.place with
  | Candidate -> None
  | Planned t | Tentative t | Taken (t, _) -> Some t

let counted x =
  match x.place with
  | Planned _ | Taken (_, (Passed | Pending)) -> true
  | Candidate | Tentative _ | Taken (_, Failed) -> false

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
  | Took (_, Passed) -> "done"
  | Took (_, Pending) -> "Jan"
  | Took (_, Failed) -> "failed"

(* x could sit in t: maybe offered, after its category's earliest semester, and not a
   master course before the master *)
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
