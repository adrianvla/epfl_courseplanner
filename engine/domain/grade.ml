(* Single canonical grade & EPFL block-compensation funnel.
   Two distinct domain types:
   - [Exam g]: individual EPFL course grade on the 0.25-step scale (1.0..6.0).
   - [Gpa g]:  continuous GPA / forwarded cycle average (1.00..6.00, never snapped to 0.25). *)
open Course

type t =
  | Exam of float
  | Gpa of float

let pass_threshold = 4.0

let clamp_exam g = Float.round (max 1.0 (min 6.0 g) *. 4.0) /. 4.0
let clamp_gpa g = max 1.0 (min 6.0 g)

let exam g = Exam (clamp_exam g)
let gpa g = Gpa (clamp_gpa g)
let value = function Exam g | Gpa g -> g

let show_exam g =
  let g = clamp_exam g in
  let q = Float.to_int (Float.round (g *. 4.0)) in
  if q mod 2 = 0 then Printf.sprintf "%.1f" g else Printf.sprintf "%.2f" g

let show_gpa g = Printf.sprintf "%.2f" g

let show = function
  | Exam g -> show_exam g
  | Gpa g -> show_gpa g

let show_avg = show_gpa

(* ECTS-weighted mean over all graded courses in [cs]. None if none are graded. *)
let weighted_avg (grades : t Code.Map.t) (cs : Course.t list) =
  let sum, weight =
    List.fold_left
      (fun (s, w) x ->
        match Code.Map.find_opt (code x) grades with
        | Some g when ects x > 0 ->
            let wt = float_of_int (ects x) in
            (s +. (value g *. wt), w +. wt)
        | _ -> (s, w))
      (0., 0.) cs
  in
  if weight <= 0. then None else Some (sum /. weight)

(* ECTS-weighted average of graded courses belonging to [cat] (taken or planned). *)
let block_avg (grades : t Code.Map.t) (cs : Course.t list) (cat : Category.t) =
  cs
  |> List.filter (fun x -> Category.equal x.counts cat && counted x)
  |> weighted_avg grades

type outcome =
  | Passed  (** grade >= 4.0 *)
  | Compensated  (** grade < 4.0 inside a compensated block whose avg >= 4.0 *)
  | Failed  (** grade < 4.0 and NOT compensated *)
  | Ungraded  (** no grade entered yet *)

let outcome (grades : t Code.Map.t) (cs : Course.t list) (x : Course.t) =
  match Code.Map.find_opt (code x) grades with
  | None -> Ungraded
  | Some g when value g >= pass_threshold -> Passed
  | Some g when x.counts.compensated && value g >= 1.0 -> (
      match block_avg grades cs x.counts with
      | Some avg when avg >= pass_threshold -> Compensated
      | _ -> Failed)
  | Some _ -> Failed

(* Whether [x] earns its ECTS under [grades]: ungraded/passed/compensated count;
   an uncompensated failing grade (< 4.0) or an Extra (`hors-plan`) course earns 0 degree ECTS. *)
let earns_ects (grades : t Code.Map.t) (cs : Course.t list) (x : Course.t) =
  counted x && x.counts.level <> Category.Extra && outcome grades cs x <> Failed
