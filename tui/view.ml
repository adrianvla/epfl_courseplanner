(* The whole screen: the layout tree with each widget under a one-line title, and the key hints.
   draw is pure: model -> size -> image. *)
open Notty
open Widgets

let title_bar ~focused name w =
  let attr = if focused then A.(fg black ++ bg lightblack ++ st bold) else dim in
  I.(
    string attr (" " ^ name ^ " ")
    <|> string dim
          (String.concat ""
             (List.init (max 0 (w - String.length name - 2)) (fun _ -> "─"))))

(* each leaf: title line, then the widget in what's left *)
let leaf f name w h =
  match List.assoc_opt name Widgets.all with
  | None -> I.void w h
  | Some draw ->
      if h < 2 then I.void w h
      else I.(title_bar ~focused:(name = f.m.focus) name w <-> draw f w (h - 1))

let key k = I.string strong k
let say s = I.string dim (" " ^ s ^ "   ")

let hints f w =
  let m = f.m in
  let x = f.selected in
  let course =
    if m.typing then
      [ key "type"; say "to search"; key "Enter"; say "keep"; key "Esc"; say "clear" ]
    else
      [ key "↑↓"; say "course"; key "Space"; say (App.cycle_label x) ]
      @ (match x.choice with
        | Course.Want _ when Course.slot x <> None -> [ key "←→"; say "slide (pins)" ]
        | _ -> [])
      @ (match x.choice with
        | Course.Want { pin = Some _; _ } -> [ key "a"; say "unpin" ]
        | _ -> [])
      @ [
          key "1 2 3 + -";
          say "rate";
          key "0";
          say "unrate";
          key "o";
          say "course page";
          key "/";
          say "search";
        ]
  in
  let screen =
    [
      key "Tab";
      say ("focus: " ^ m.focus);
      key "[ ]";
      say "move";
      key "< >";
      say "resize";
      key "f";
      say "flip";
      key "w";
      say ("layout: " ^ fst (List.nth m.layouts m.current));
    ]
  in
  let saving =
    (if App.dirty m then [ I.string A.(fg white ++ st bold) "* unsaved  " ] else [])
    @ [
        key "s";
        say "save";
        key "u";
        say "undo";
        key "q";
        say (if m.quitting then "again to discard and quit" else "quit");
      ]
  in
  let line parts = I.hcrop 0 (max 0 (I.width (I.hcat parts) - w)) (I.hcat parts) in
  I.vcat [ line course; line (screen @ saving) ]

let hint_lines = 2
let body _m (w, h) = (w, h - hint_lines)

(* the catalogue's own height, for scrolling *)
let catalogue_height m size =
  let w, h = body m size in
  match Layout.size_of "catalogue" (App.layout m) w h with
  | Some (_, ch) -> ch - 2
  | None -> 0

let draw (m : App.model) size =
  let f = Widgets.frame m in
  let w, h = body m size in
  I.(Layout.render (leaf f) (App.layout m) w h <-> hints f w)
