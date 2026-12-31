(* The whole screen: the layout tree with each widget under a one-line title,
   a sleek one-line bottom status bar, and at most one active modal overlay.
   draw is pure: model -> size -> model * image. *)
open Notty

let title_bar ~focused name w =
  let attr = if focused then Theme.focus_title else Theme.idle_title in
  let rule = String.concat "" (List.init (max 0 (w - String.length name - 2)) (fun _ -> "─")) in
  I.(Canvas.text attr (" " ^ name ^ " ") <|> Canvas.text Theme.dim rule)

(* each leaf: title line, then the widget in what's left *)
let leaf (f : Frame.t) name w h =
  match List.assoc_opt name Widgets.all with
  | None -> I.void w h
  | Some draw ->
      if h < 2 then I.void w h
      else I.(title_bar ~focused:(name = f.m.focus) name w <-> draw f w (h - 1))

let status_lines = 1
let body (w, h) = (w, max 0 (h - status_lines))

(* exact height of a widget leaf (1 title line + natural content); Layout.column_sizes
   adds 1 breathing line between panes automatically when surplus height permits *)
let measure (f : Frame.t) name w =
  Option.map (fun ch -> ch + 1) (Widgets.content_height f name w)

let fit (f : Frame.t) name w avail =
  if avail < 2 then Some avail
  else
    Option.map (fun ch -> ch + 1) (Widgets.fitted_content_height f name w (avail - 1))

(* the catalogue's own height, for scrolling *)
let catalogue_height (f : Frame.t) size =
  let m = f.m in
  let w, h = body size in
  let extra = if (App.active m).source = "" then 0 else 1 in
  match
    Layout.size_of ~measure:(measure f) ~fit:(fit f) "catalogue" (App.layout m) w h
  with
  | Some (_, ch) -> max 1 (ch - 2 - extra)
  | None -> 0

(* the preview can't scroll past its end; the limit depends on the screen, so it's set here *)
let clamp_info (m : App.model) size =
  match (m.overlay, App.selected m) with
  | Some (Info n), Some x ->
      let note = Code.Map.find_opt (Course.code x) (App.state m).notes in
      { m with overlay = Some (Info (min n (Info_popup.max_scroll ?note x size))) }
  | _ -> m

let draw (m : App.model) ((w, h) as size) =
  let m = clamp_info m size in
  let f = Frame.of_model m in
  let m = Catalogue.scroll (catalogue_height f size) f in
  let f = { f with m } in
  let bw, bh = body size in
  let layout =
    if bh = 0 then I.empty
    else
      Canvas.fit bw bh
        (Layout.render ~measure:(measure f) ~fit:(fit f) (leaf f) (App.layout m) bw bh)
  in
  let bar = if h = 0 then I.empty else Status_bar.draw f w in
  let screen = Canvas.fit w h I.(layout <-> bar) in
  let screen =
    match m.overlay with
    | None -> screen
    | Some (Filter d) ->
        Filter_popup.draw f d.editor (List.length f.visible) size screen
    | Some (Constraint_edit d) ->
        Filter_popup.draw_constraint f ~editing:(d.target <> Line_codec.New) ~hard:d.hard
          d.editor size screen
    | Some (Grade_edit ed) -> Grade_popup.draw f ed size screen
    | Some (Note_edit (ed, _)) -> Note_popup.draw f ed size screen
    | Some (Equiv_edit d) -> Equiv_popup.draw f d size screen
    | Some (Counts_picker idx) -> Counts_picker.overlay f idx size screen
    | Some (Program_picker row) -> Program_picker.overlay f row size screen
    | Some (Timeline_editor idx) -> Program_picker.timeline_overlay f idx size screen
    | Some (Info n) -> Info_popup.draw f n size screen
    | Some Help -> Help.overlay size screen
  in
  (m, screen)
