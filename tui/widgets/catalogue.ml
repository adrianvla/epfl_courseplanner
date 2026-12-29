open Notty
open Course

(* ══ catalogue: choose courses, grouped by when they're given ══ *)
let strip_w = 4

let strip_labels (f : Frame.t) =
  I.hcat
    (List.map
       (fun t ->
         Canvas.line_bg Theme.surface strip_w
           (Canvas.text Theme.dim (" " ^ Profile.short_tag f.p t)))
       (Profile.future f.p))

let strip ?(back = Theme.surface) (f : Frame.t) (x : Course.t) =
  let mark t =
    let here = slot x = Some t in
    let s, attr =
      match x.choice with
      | Took _ -> (" ", Theme.plain)
      | Want { pin = Some _; _ } when here -> ("◆", Theme.strong)
      | Want _ when here -> ("●", if counted x then Theme.plain else Theme.dim)
      | _ when possible f.p x t ->
          ((if Offer.eval x.info.offer t = Offer.Unsure then "?" else "·"), Theme.dim)
      | _ -> (" ", Theme.plain)
    in
    let attr =
      if here && (Frame.health_of f (code x)).level = Broken then Theme.bad else attr
    in
    Canvas.line_bg back strip_w (Canvas.text ~back attr (" " ^ s))
  in
  I.hcat (List.map mark (Profile.future f.p))

let group_name : App.group -> string = function
  | Autumn_only -> "Autumn"
  | Spring_only -> "Spring"
  | Either -> "Autumn or spring"
  | History -> "Taken"

type line = Header of App.group * Course.t list | Course of Course.t | Blank

let layout (f : Frame.t) =
  f.grouped
  |> List.concat_map (fun (gr, xs) ->
      (Header (gr, xs) :: List.map (fun x -> Course x) xs) @ [ Blank ])

let cursor_line (m : App.model) lines =
  let rec find i = function
    | [] -> 0
    | Course x :: _ when Some (code x) = m.cursor -> i
    | _ :: rest -> find (i + 1) rest
  in
  find 0 lines

(* move [top] only when the cursor gets within 2 lines of an edge *)
let scroll h (f : Frame.t) =
  let m = f.m in
  let lines = layout f in
  let cur = cursor_line m lines in
  let top =
    if cur < m.top + 2 then cur - 2
    else if cur > m.top + h - 3 then cur - h + 3
    else m.top
  in
  { m with top = max 0 (min (List.length lines - h) top) }

let catalogue (f : Frame.t) w h =
  let fixed = 40 + (strip_w * List.length (Profile.future f.p)) in
  let name_w = max 0 (min 34 (w - fixed)) in
  let cells ?(back = Theme.surface) x =
    [
      Canvas.Table.cell (Paint.choice ~back x);
      Canvas.Table.cell (Paint.health_mark ~back f x);
      Canvas.Table.cell (Paint.level ~back x);
      Canvas.Table.cell (Paint.code ~back f (code x));
      Canvas.Table.cell (Paint.course_name ~back ~width:name_w f x);
      Canvas.Table.text ~back ~attr:Theme.dim ~right:true (string_of_int (ects x));
      Canvas.Table.cell (Paint.rating ~back f x);
    ]
  in
  let ws = Canvas.Table.widths (List.map cells f.cs) in
  let row_w = Canvas.Table.total_width ws in
  let header gr xs =
    let chosen_xs = List.filter chosen xs in
    I.hcat
      [
        Canvas.text Theme.bold (group_name gr);
        (if gr = History then I.empty
         else
           Canvas.text Theme.dim
             (Printf.sprintf "   %d chosen, %d ECTS" (List.length chosen_xs)
                (Plan.ects chosen_xs)));
      ]
  in
  let render_line = function
    | Header (gr, xs) -> header gr xs
    | Course x ->
        let back = if Frame.is_selected f (code x) then Theme.selected_bg else Theme.surface in
        let left = Canvas.line_bg back row_w (Canvas.Table.row ~back ws (cells ~back x)) in
        Canvas.line_bg back w I.(left <|> strip ~back f x)
    | Blank -> I.void 0 1
  in
  let search =
    let query = App.active f.m in
    if f.visible = [] then
      I.(Canvas.text Theme.warn "No matches  / " <|> Paint.filter_expr query.source)
    else if query.source = "" then I.void row_w 1
    else
      I.(
        Canvas.text Theme.strong (Printf.sprintf "%d  / " (List.length f.visible))
        <|> Paint.filter_expr query.source)
  in
  let labels = I.(Canvas.line_bg Theme.surface row_w search <|> strip_labels f) in
  let lines = layout f in
  Canvas.fit w h
    (I.vcat
       (labels
       :: (lines
          |> List.filteri (fun i _ -> i >= f.m.top && i < f.m.top + h - 1)
          |> List.map render_line)))
