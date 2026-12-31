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
  | Some (App.Constraint_edit _) ->
      [
        hint "Enter" "save rule";
        hint "Esc" "cancel";
        hint "Tab" "complete";
        hint "Ctrl-T" "hard/soft";
        hint "F1" "syntax";
      ]
  | Some (App.Grade_edit _) ->
      [
        hint "Enter" "save grade";
        hint "Tab" "complete course";
        hint "clear/-" "remove";
        hint "Esc" "cancel";
      ]
  | Some (App.Note_edit _) -> [] (* the notes editor has its own key line *)
  | Some (App.Equiv_edit _) ->
      [
        hint "n" "new equiv";
        hint "d" "delete";
        hint "Enter" "save";
        hint "Esc" "done";
      ]
  | Some (App.Counts_picker _) ->
      [
        hint "↑↓" "category";
        hint "Enter/Space" "apply";
        hint "u" "undo";
        hint "Esc" "cancel";
      ]
  | Some (App.Program_picker _) ->
      [ hint "↑↓" "level"; hint "←→/Space" "change"; hint "T" "timeline"; hint "Esc" "done" ]
  | Some (App.Timeline_editor _) ->
      [
        hint "←→" "sem";
        hint "m" "merge next";
        hint "M" "merge season";
        hint "x" "split";
        hint "p" "plan from";
        hint "< >" "MA1";
        hint "+ -" "horizon";
        hint "Esc" "done";
      ]
  | Some App.Help -> [ hint "F1/Esc" "close" ]
  | Some (App.Info _) -> [] (* the preview has its own key line *)
  | None when m.focus = "constraints" ->
      [
        hint "n" "new rule";
        hint "e" "edit";
        hint "Space" "on/off";
        hint "t" "hard/soft";
        hint "d" "delete";
        hint "f" "filter bad";
        hint "Esc" "back";
      ]
  | None when m.focus = "week" ->
      [
        hint "←→" "semester";
        hint "a" "follow selection";
        hint "p" (if m.week_clean then "full view" else "clean view");
        hint "P" "print";
      ]
      @ (match f.selected with
        | Some _ -> [ hint "n" "notes"; hint "i" "preview" ]
        | None -> [])
      @ [ hint "w" "layout" ]
  | None -> (
      match f.selected with
      | None ->
          [ hint "/" "filter"; hint "b" "blocks"; hint "S" "section" ]
          @ (if m.filter.source = "" then [] else [ hint "Esc" "clear" ])
          @ [ hint "w" "layout" ]
      | Some x ->
          let failed = Grade.outcome f.st.grades f.cs x = Grade.Failed in
          [ hint "Space" (App.cycle_label ~failed x); hint "G" "grade"; hint "C" "counts"; hint "n" "notes"; hint "i" "preview" ]
          @ (match x.choice with
            | Course.Want _ when Course.slot x <> None -> [ hint "←→" "slide" ]
            | _ -> [])
          @ (match x.choice with
            | Course.Want { pin = Some _; _ } -> [ hint "a" "unpin" ]
            | _ -> [])
          @ [
              hint "g" ("by " ^ App.grouping_name m.grouping);
              hint "b" "block";
              hint "/" "filter";
            ]
          @ (if m.filter.source = "" then [] else [ hint "I/M/X" "bulk"; hint "Esc" "clear" ])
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
  let section_info =
    I.(
      Canvas.text ~back:bg Theme.strong "S "
      <|> Canvas.text ~back:bg Theme.accent (Program.show f.p.program)
      <|> Canvas.space ~back:bg 2
      <|> hint "T" "timeline"
      <|> Canvas.space ~back:bg 2
      <|> hint "E" "equiv"
      <|> Canvas.space ~back:bg 2
      <|> hint "N" (if m.show_names then "codes" else "names"))
  in
  let layout_info =
    let lname = App.layout_name m in
    if m.focus = lname then Canvas.text ~back:bg Theme.dim lname
    else Canvas.text ~back:bg Theme.dim (lname ^ "·" ^ m.focus)
  in
  dirty @ [ section_info; layout_info; hint "F1" "help" ]

let draw (f : Frame.t) w =
  let right = I.(Canvas.hjoin ~sep:gap (right_status f) <|> Canvas.space ~back:bg 1) in
  let left_budget = max 0 (w - I.width right - 3) in
  let left_items = Canvas.hfit ~sep:gap left_budget (left_hints f) in
  let left = if I.width left_items = 0 then I.empty else I.(Canvas.space ~back:bg 1 <|> left_items) in
  Canvas.split_lr ~back:bg w left right
