(* Semantic visual palette and domain-to-style funnels.
   No raw Notty colors should appear in widgets or overlays; everything routes through here. *)
open Notty

(* ── surfaces ── *)
let surface = A.empty
let selected_bg = A.(bg (gray 4))
let passive_selected_bg = A.(bg (gray 2))
let cursor_bg ~focused = if focused then selected_bg else passive_selected_bg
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
let slot_lecture_box = A.(fg black ++ bg lightblue)
let slot_exercises_box = A.(fg black ++ bg green)
let slot_lab_box = A.(fg black ++ bg magenta)
let slot_lecture_selected = A.(fg black ++ bg lightblue ++ st bold)
let slot_exercises_selected = A.(fg black ++ bg green ++ st bold)
let slot_lab_selected = A.(fg black ++ bg magenta ++ st bold)
let slot_tentative_bg = A.(bg (gray 3))
let clash = A.(fg white ++ bg red)
let clash_selected = A.(fg white ++ bg red ++ st bold)
let clash_flash_code on =
  if on then A.(fg white ++ bg red ++ st bold)
  else A.(fg red ++ st bold ++ st underline)

(* ── constraint / conflict amber-orange palette ── *)
let amber = A.rgb ~r:5 ~g:3 ~b:0
let amber_bright = A.rgb ~r:5 ~g:4 ~b:1
let amber_dim = A.rgb ~r:3 ~g:2 ~b:0
let amber_bg_dark = A.rgb ~r:2 ~g:1 ~b:0
let rule_badge = A.(fg amber ++ st bold)
let rule_zone = A.(fg amber_dim)
let rule_zone_focus = A.(fg amber ++ bg amber_bg_dark)
let rule_soft_box = A.(fg black ++ bg amber_bright)
let rule_flash_box on =
  if on then A.(fg black ++ bg amber ++ st bold)
  else A.(fg amber_bright ++ bg amber_bg_dark ++ st bold)
let rule_flash_code on =
  if on then A.(fg black ++ bg amber ++ st bold)
  else A.(fg amber_bright ++ st bold ++ st underline)

(* Unified code-flash funnel differentiating Clash (red) vs Rule (amber/orange). *)
let alert_flash_code ~kind on =
  match kind with
  | Frame.Clash -> clash_flash_code on
  | Frame.Rule -> rule_flash_code on

let focus_title = A.(fg black ++ bg lightblack ++ st bold)
let idle_title = dim
let caret_style = A.(st reverse)
let selected_emphasis = A.(selected_bg ++ st bold)
let neighbour_emphasis = A.(st bold ++ st underline)

(* compose styles / layer foreground onto a surface background *)
let on back attr = A.(back ++ attr)
let emph attr = A.(attr ++ st bold)

(* a rule drawn under a line of text: hour boundaries that take no height *)
let ruled attr = A.(attr ++ st underline)
let dim_italic = A.(dim ++ st italic)

(* ── domain -> style funnels ── *)
let of_prereq_kind : Prereq.kind -> A.t = function
  | Required -> required
  | Recommended -> recommended

let of_slot_kind : Slot.kind -> A.t = function
  | Lecture -> slot_lecture
  | Exercises -> slot_exercises
  | Lab -> slot_lab

let of_slot_box : Slot.kind -> A.t = function
  | Lecture -> slot_lecture_box
  | Exercises -> slot_exercises_box
  | Lab -> slot_lab_box

let of_slot_selected : Slot.kind -> A.t = function
  | Lecture -> slot_lecture_selected
  | Exercises -> slot_exercises_selected
  | Lab -> slot_lab_selected

let of_severity : Check.severity -> A.t = function
  | Blocking -> bad
  | Advisory -> warn

let of_health : Health.level -> A.t = function
  | Ok -> plain
  | Shaky -> warn
  | Broken -> bad

(* Single canonical funnel for candidate semester-slot fit (catalogue dots & inspector). *)
let of_slot_fit : Placement.slot_fit -> A.t = function
  | Fit_ok -> good
  | Fit_warn -> warn
  | Fit_bad -> A.(fg red ++ st bold)

let of_load ?(quiet_ok = false) ~max n =
  match max with
  | None -> if quiet_ok then plain else good
  | Some cap ->
      if n > cap then bad
      else if n = cap then warn
      else if quiet_ok then plain
      else good

let of_rating r = if r >= 3. then good else if r >= 2.5 then plain else dim

let of_choice : Course.choice -> A.t = function
  | Want { sure = true; _ } -> plain
  | Want { sure = false; _ } | Took _ | Out -> dim

let of_grade_outcome : Grade.outcome -> A.t = function
  | Passed -> good
  | Compensated -> warn
  | Failed -> bad
  | Ungraded -> dim

let of_token (kind : Expr_lexer.kind) word =
  let lw = String.lowercase_ascii word in
  match kind with
  | Open | Close -> warn
  | String_literal -> good
  | Op -> required
  | Head -> accent_bold
  | Atom
    when List.mem lw Filter.literals
         || List.mem lw Plan_constraint.constraint_literals
         || String.contains word '/'
         || word = "*" || word = "**" ->
      accent_bold
  | Atom when float_of_string_opt word <> None -> required
  | Atom -> A.(fg white)
  | Space -> plain
