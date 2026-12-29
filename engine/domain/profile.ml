(* Whose plan this is: the timeline and the planner's limits. Comes from config.sexp. *)

type timeline = {
  bachelor_start : Sem.t;  (** BA1 *)
  master_start : Sem.t;  (** MA1 — the first master semester *)
  now : Sem.t;  (** the current semester; earlier ones are history *)
  horizon : Sem.t;  (** the last semester planned *)
}

type t = {
  bachelor_start : Sem.t;  (** BA1 *)
  master_start : Sem.t;  (** the first master semester *)
  now : Sem.t;  (** the current semester; earlier ones are history *)
  horizon : Sem.t;  (** the last semester planned *)
  max_load : int option;  (** most ECTS per future semester, or None when uncapped *)
  program : Program.t;  (** active bachelor/master/minor sections *)
}

let timeline_of p =
  {
    bachelor_start = p.bachelor_start;
    master_start = p.master_start;
    now = p.now;
    horizon = p.horizon;
  }

let with_timeline p (tl : timeline) =
  {
    p with
    bachelor_start = tl.bachelor_start;
    master_start = tl.master_start;
    now = tl.now;
    horizon = tl.horizon;
  }

let shift_sem t d = Sem.of_index (Sem.index t + d)

let over_cap p n =
  match p.max_load with
  | Some cap -> n > cap
  | None -> false

let span p = Sem.range p.now p.horizon (* shown *)
let future p = Sem.range (Sem.next p.now) p.horizon (* plannable *)
let is_future p t = Sem.index t > Sem.index p.now
let is_master p t = Sem.index t >= Sem.index p.master_start

(* BA3, BA6/MA1 (if conditional overlap), MA1, MA2 ... *)
let tag p t =
  let ba = Sem.index t - Sem.index p.bachelor_start + 1
  and ma = Sem.index t - Sem.index p.master_start + 1 in
  if ma >= 1 && ba <= 6 then Printf.sprintf "BA%d/MA%d" ba ma
  else if ma >= 1 then Printf.sprintf "MA%d" ma
  else Printf.sprintf "BA%d" ba

(* compact <=4-char tag for narrow strips/tiles; preserves both BA & MA when overlapping *)
let short_tag p t =
  let ba = Sem.index t - Sem.index p.bachelor_start + 1
  and ma = Sem.index t - Sem.index p.master_start + 1 in
  if ma >= 1 && ba <= 6 then Printf.sprintf "B%dM%d" ba ma
  else if ma >= 1 then Printf.sprintf "MA%d" ma
  else Printf.sprintf "BA%d" ba

let label p t = Printf.sprintf "%-7s %s %d" (tag p t) (Sem.season_name t) t.year

(* "BA5" -> the semester it names, in this timeline *)
let of_tag p s =
  let num k = int_of_string_opt (String.sub s k (String.length s - k)) in
  let at base n = Sem.of_index (Sem.index base + n - 1) in
  if String.length s > 2 && String.sub s 0 2 = "BA" then
    Option.map (at p.bachelor_start) (num 2)
  else if String.length s > 2 && String.sub s 0 2 = "MA" then
    Option.map (at p.master_start) (num 2)
  else None
