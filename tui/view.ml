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

(* the catalogue's own height, for scrolling *)
let catalogue_height (m : App.model) size =
  let w, h = body size in
  match Layout.size_of "catalogue" (App.layout m) w h with
  | Some (_, ch) -> ch - 2
  | None -> 0

let draw (m : App.model) ((w, h) as size) =
  let f = Frame.of_model m in
  let m = Catalogue.scroll (catalogue_height m size) f in
  let f = { f with m } in
  let bw, bh = body size in
  let layout =
    if bh = 0 then I.empty else Canvas.fit bw bh (Layout.render (leaf f) (App.layout m) bw bh)
  in
  let bar = if h = 0 then I.empty else Status_bar.draw f w in
  let screen = Canvas.fit w h I.(layout <-> bar) in
  let screen =
    match m.overlay with
    | None -> screen
    | Some (Filter d) -> Filter_popup.draw m.world d.editor (List.length f.visible) size screen
    | Some Constraints -> Constraints.overlay f size screen
    | Some Help -> Help.overlay size screen
  in
  (m, screen)
