(* A course: what it counts as, when it's given, where it sits in the plan. *)
open Sem

type area = CAIS | CG | Theory | PLFM | DC
type bach = BlockA | BlockB | BlockC | Option | Project | Shs
type ma = Core of area | Minor | MaOption | Research | ShsMa | Thesis
type bucket = Bach of bach | Ma of ma
type status = Done | Jan | In | Maybe | Check of string

type t = {
  code : string;
  name : string;
  ects : int;
  bucket : bucket;
  offer : Offer.t;
  slot : Sem.t option;  (** [None] = the bench *)
  status : status;
}

(* shorthands for the data table *)
let c code name ects bucket offer slot status =
  { code; name; ects; bucket; offer; slot; status }

let at t = Some t
let bench = None

(* properties *)
let is_ma x =
  match x.bucket with
  | Ma _ -> true
  | Bach _ -> false

let counted x = x.status <> Maybe

let locked x =
  match x.status with
  | Done | Jan -> true (* already taken *)
  | _ -> false

(* x could sit in t: maybe offered, and not a master course before the master *)
let possible x t = x.offer t <> Offer.No && ((not (is_ma x)) || is_master t)

(* what's wrong with x sitting in t, worst first *)
type issue = Not_given | Too_early | Unsure_year of int | Note of string

let issue x t =
  match (x.offer t, is_ma x && not (is_master t)) with
  | Offer.No, _ -> Some Not_given
  | _, true -> Some Too_early
  | Offer.Unsure, _ -> Some (Unsure_year t.year)
  | Offer.Yes, _ -> (
      match x.status with
      | Check why -> Some (Note why)
      | _ -> None)

let current_issue x = Option.bind x.slot (issue x)

let issue_text = function
  | Not_given -> "not given then"
  | Too_early -> "master course before the master"
  | Unsure_year y -> Printf.sprintf "alternate years: is %d one?" y
  | Note s -> s

(* names *)
let area_name = function
  | CAIS -> "CAIS"
  | CG -> "CG"
  | Theory -> "Theory"
  | PLFM -> "PLFM"
  | DC -> "DC"

let bucket_name = function
  | Bach BlockA -> "Block A"
  | Bach BlockB -> "Block B"
  | Bach BlockC -> "Block C"
  | Bach Option -> "option"
  | Bach Project -> "project"
  | Bach Shs -> "SHS"
  | Ma (Core ar) -> "core " ^ area_name ar
  | Ma Minor -> "minor"
  | Ma MaOption -> "MA option"
  | Ma Research -> "research"
  | Ma ShsMa -> "SHS master"
  | Ma Thesis -> "thesis"

let status_source = function
  | Done -> "Done"
  | Jan -> "Jan"
  | In -> "In"
  | Maybe -> "Maybe"
  | Check s -> Printf.sprintf "(Check %S)" s
