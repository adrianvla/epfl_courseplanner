(* ══ the registry: widget names -> drawing functions + intrinsic height hints ══ *)
let all =
  [
    ("catalogue", Catalogue.catalogue);
    ("dag", Dag_view.widget);
    ("calendar", Weeks.overview);
    ("constraints", Constraints.widget);
    ("inspector", Constraints.inspector);
    ("detail", Detail.detail);
    ("weeks", Weeks.weeks);
    ("week", Weeks.week);
  ]

let names = List.map fst all

(* Natural content height (excluding the 1-line title bar) for widgets that have a
   well-defined compact size, so Column layouts reclaim unused black space and give
   it to unbounded scrollable siblings (like `constraints`) and `calendar`. *)
let content_height (f : Frame.t) name w =
  match name with
  | "calendar" -> Some (Weeks.overview_desired_height f w)
  | "dag" -> Some (Dag_view.natural_height f w)
  | _ -> None

(* Actual rendered content height when constrained to [avail_h]. Differs from
   [min avail_h (content_height)] for stepped widgets like [calendar] whose hour
   bins jump from 1h to 2h, returning the unused slack to sibling panes. *)
let fitted_content_height (f : Frame.t) name w avail_h =
  match name with
  | "calendar" -> Some (Weeks.overview_rendered_height f w avail_h)
  | _ -> Option.map (min avail_h) (content_height f name w)
