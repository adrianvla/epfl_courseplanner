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

type info = {
  code : Code.t;
  name : string;
  ects : int;
  listed : listed list;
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

(* x could sit in t: maybe offered, after its category's earliest semester, and not a
   master course before the master *)
let possible p x t =
  Offer.eval x.info.offer t <> Offer.No
  && Option.fold ~none:true
       ~some:(fun t0 -> Sem.index t >= Sem.index t0)
       x.counts.not_before
  && ((not (is_master x)) || Profile.is_master p t)
