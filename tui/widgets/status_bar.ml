open Notty

(* ══ bottom status bar: one calm, high-signal contextual line ══ *)
let bg = Theme.bar_bg
let gap = Canvas.space ~back:bg 3
let hint k d = Paint.key_hint ~back:bg k d

let left_hints (f : Frame.t) =
  let m = f.m in
  match m.overlay with
  | Some (App.Filter _) ->
      [
        hint "Enter" "apply";
        hint "Esc" "cancel";
        hint "Tab" "complete";
        hint "F1" "syntax";
        hint "Ctrl-U" "clear";
        hint "↑↓" "course";
      ]
  | Some App.Constraints ->
      [
        hint "↑↓" "course";
        hint "←→" "slide";
        hint "Space" "cycle";
        hint "a" "unpin";
        hint "c/Esc" "close";
      ]
  | Some App.Help -> [ hint "F1/Esc" "close" ]
  | None -> (
      match f.selected with
      | None ->
          [ hint "/" "filter" ]
          @ (if m.filter.source = "" then [] else [ hint "Esc" "clear filter" ])
          @ [ hint "w" "layout" ]
      | Some x ->
          [ hint "Space" (App.cycle_label x) ]
          @ (match x.choice with
            | Course.Want _ when Course.slot x <> None -> [ hint "←→" "slide" ]
            | _ -> [])
          @ (match x.choice with
            | Course.Want { pin = Some _; _ } -> [ hint "a" "unpin" ]
            | _ -> [])
          @ [ hint "/" "filter" ]
          @ (if m.filter.source = "" then [] else [ hint "Esc" "clear" ])
          @ [ hint "c" "constraints"; hint "w" "layout" ])

let right_status (f : Frame.t) =
  let m = f.m in
  let dirty =
    if m.quitting then
      [ Canvas.text ~back:bg (Theme.emph Theme.bad) "q again to discard & quit" ]
    else if App.dirty m then
      [
        Canvas.text ~back:bg (Theme.emph Theme.warn) "* unsaved";
        hint "s" "save";
      ]
    else []
  in
  let layout_info =
    let lname = App.layout_name m in
    if m.focus = lname then Canvas.text ~back:bg Theme.accent lname
    else
      I.hcat
        [
          Canvas.text ~back:bg Theme.accent lname;
          Canvas.text ~back:bg Theme.dim (" · " ^ m.focus);
        ]
  in
  dirty @ [ layout_info; hint "F1" "help" ]

let draw (f : Frame.t) w =
  let right = I.(Canvas.hjoin ~sep:gap (right_status f) <|> Canvas.space ~back:bg 1) in
  let left_budget = max 0 (w - I.width right - 3) in
  let left_items = Canvas.hfit ~sep:gap left_budget (left_hints f) in
  let left = if I.width left_items = 0 then I.empty else I.(Canvas.space ~back:bg 1 <|> left_items) in
  Canvas.split_lr ~back:bg w left right
