(* What a course counts as in your programs: Block A, a core course, the minor... *)

type level = Bachelor | Master

(** a category name; distinct from course codes by type *)
type id = Id of string [@@unboxed]

type t = {
  id : id;
  level : level;
  group : string option;  (** e.g. core: several categories counted together *)
  compulsory : bool;  (** claims semester space first in the projection *)
  one_per_semester : bool;  (** e.g. SHS: at most one course of it per semester *)
  not_before : string option;  (** e.g. Block C: "BA5", resolved dynamically on Profile *)
}

let name (Id s) = s
let equal a b = a.id = b.id
