(* The screen layout as data: a tree of splits, like a tiling window manager.
   Leaves are widget names; the tui decides what each name draws. *)

type size = Weight of int | Fixed of int
type t = Widget of string | Row of (size * t) list | Column of (size * t) list

let default_widgets =
  [
    "catalogue";
    "projection";
    "calendar";
    "constraints";
    "inspector";
    "rules";
    "detail";
    "weeks";
  ]

let rec widgets = function
  | Widget w -> [ w ]
  | Row cs | Column cs -> List.concat_map (fun (_, c) -> widgets c) cs
