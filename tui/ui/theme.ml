(* Semantic visual palette and domain-to-style funnels.
   No raw Notty colors should appear in widgets or overlays; everything routes through here. *)
open Notty

(* ── surfaces ── *)
let surface = A.empty
let selected_bg = A.(bg (gray 4))
let bar_bg = A.(bg (gray 2))
let popup_bg = A.(bg (gray 2))
let popup_border = A.(fg (gray 9))

(* ── semantic foregrounds & modifiers ── *)
let plain = A.empty
let dim = A.(fg lightblack)
let good = A.(fg green)
let warn = A.(fg yellow)
let bad = A.(fg red)
let accent = A.(fg cyan)
let accent_bold = A.(fg cyan ++ st bold)
let bold = A.(st bold)
let italic = A.(st italic)
let strong = A.(fg white ++ st bold)
let required = A.(fg magenta)
let recommended = A.(fg cyan)
let slot_lecture = A.(fg lightblue)
let slot_exercises = A.(fg green)
let slot_lab = A.(fg magenta)
let clash = A.(fg white ++ bg red)
let focus_title = A.(fg black ++ bg lightblack ++ st bold)
let idle_title = dim
let caret_style = A.(st reverse)
let selected_emphasis = A.(selected_bg ++ st bold)
let neighbour_emphasis = A.(st bold ++ st underline)

(* compose styles / layer foreground onto a surface background *)
let on back attr = A.(back ++ attr)
let emph attr = A.(attr ++ st bold)
let dim_italic = A.(dim ++ st italic)

(* ── domain -> style funnels ── *)
let of_prereq_kind : Prereq.kind -> A.t = function
  | Required -> required
  | Recommended -> recommended

let of_slot_kind : Slot.kind -> A.t = function
  | Lecture -> slot_lecture
  | Exercises -> slot_exercises
  | Lab -> slot_lab

let of_constraint_status : Constraint.status -> A.t = function
  | Satisfied -> good
  | Advisory -> warn
  | Violated -> bad

let of_constraint_kind : Constraint.kind -> A.t = function
  | Hard -> accent
  | Soft -> dim

let of_severity : Check.severity -> A.t = function
  | Blocking -> bad
  | Advisory -> warn

let of_health : Health.level -> A.t = function
  | Ok -> plain
  | Shaky -> warn
  | Broken -> bad

let of_load ?(quiet_ok = false) ~max n =
  if n > max then bad
  else if n = max then warn
  else if quiet_ok then plain
  else good

let of_rating r = if r >= 3. then good else if r >= 2.5 then plain else dim

let of_choice : Course.choice -> A.t = function
  | Want { sure = true; _ } | Took (_, Pending) -> plain
  | Want { sure = false; _ } | Took (_, Passed) | Out -> dim
  | Took (_, Failed) -> bad

let of_token (kind : Filter_syntax.kind) word =
  match kind with
  | Open | Close -> warn
  | String_literal -> good
  | Head -> accent_bold
  | Atom when List.mem word Filter.literals -> accent_bold
  | Atom when int_of_string_opt word <> None || List.mem word Filter.comparison_names ->
      required
  | Atom -> A.(fg white)
  | Space -> plain
