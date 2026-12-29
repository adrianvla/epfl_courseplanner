open Notty
open Course
open Widget_base

(* ══ catalogue: choose courses, grouped by when they're given ══ *)
let choice_cell x =
  match x.choice with
  | Want { sure = true; _ } -> cell "in"
  | Want { sure = false; _ } -> cell ~attr:dim "maybe"
  | Out -> cell ""
  | Took (_, Passed) -> cell ~attr:dim "done"
  | Took (_, Pending) -> cell "Jan"
  | Took (_, Failed) -> cell ~attr:bad "failed"

let mark_cell f x =
  let h = health_of f (code x) in
  match (h.level, h.via) with
  | Broken, [] -> cell ~attr:bad "✗"
  | Broken, _ -> cell ~attr:bad "⊘"
  | Shaky, _ -> cell ~attr:warn "!"
  | Ok, _ when Code.Map.mem (code x) f.w.notes -> cell ~attr:warn "?"
  | Ok, _ -> cell " "

let rating_cell f x =
  let own = Code.Map.find_opt (code x) f.st.ratings in
  let attr r = if r >= 3. then good else if r >= 2.5 then A.empty else dim in
  match (own, World.interest f.w f.st (code x)) with
  | _, None -> cell ""
  | Some o, Some e when e > o -> cell ~attr:(attr e) (Rating.show o ^ "↑" ^ Rating.show e)
  | None, Some e -> cell ~attr:(attr e) ("↑" ^ Rating.show e)
  | Some o, Some _ -> cell ~attr:(attr o) (Rating.show o)

let level_cell x = cell ~attr:dim (if is_master x then "MA" else "BA")

(* the options, one column per plannable semester:
   ● lands here, ◆ pinned here, · could go here, ? maybe given, blank: can't *)
let strip_w = 4

let strip_labels f =
  I.hcat
    (List.map
       (fun t ->
         I.hsnap ~align:`Left strip_w (I.string dim (" " ^ Profile.short_tag f.p t)))
       (Profile.future f.p))

let strip ?(back = A.empty) f x =
  let mark t =
    let here = slot x = Some t in
    let s, attr =
      match x.choice with
      | Took _ -> (" ", A.empty)
      | Want { pin = Some _; _ } when here -> ("◆", strong)
      | Want _ when here -> ("●", if counted x then A.empty else dim)
      | _ when possible f.p x t ->
          ((if Offer.eval x.info.offer t = Offer.Unsure then "?" else "·"), dim)
      | _ -> (" ", A.empty)
    in
    let attr = if here && (health_of f (code x)).level = Broken then bad else attr in
    I.hsnap ~align:`Left strip_w (I.string A.(attr ++ back) (" " ^ s))
  in
  I.hcat (List.map mark (Profile.future f.p))

let group_name : App.group -> string = function
  | Autumn_only -> "Autumn"
  | Spring_only -> "Spring"
  | Either -> "Autumn or spring"
  | History -> "Taken"

type line = Header of App.group | Course of Course.t | Blank

let layout f =
  let order = f.visible in
  App.groups
  |> List.concat_map (fun gr ->
      match List.filter (fun x -> App.group f.p x = gr) order with
      | [] -> []
      | here -> (Header gr :: List.map (fun x -> Course x) here) @ [ Blank ])

let cursor_line (m : App.model) lines =
  let rec find i = function
    | [] -> 0
    | Course x :: _ when Some (code x) = m.cursor -> i
    | _ :: rest -> find (i + 1) rest
  in
  find 0 lines

(* move [top] only when the cursor gets within 2 lines of an edge *)
let scroll h f =
  let m = f.m in
  let lines = layout f in
  let cur = cursor_line m lines in
  let top =
    if cur < m.top + 2 then cur - 2
    else if cur > m.top + h - 3 then cur - h + 3
    else m.top
  in
  { m with top = max 0 (min (List.length lines - h) top) }

let catalogue f w h =
  let fixed = 40 + (strip_w * List.length (Profile.future f.p)) in
  let name_w = max 0 (min 34 (w - fixed)) in
  let cells x =
    [
      choice_cell x;
      mark_cell f x;
      level_cell x;
      cell ~attr:(code_attr f (code x)) (name (code x));
      cell
        ~attr:
          (if (health_of f (code x)).level = Broken then bad
           else if counted x then A.empty
           else dim)
        (truncate name_w x.info.name);
      cell ~attr:dim ~right:true (string_of_int (ects x));
      rating_cell f x;
    ]
  in
  let ws = widths (List.map cells f.cs) in
  let row_w =
    List.fold_left ( + ) 0 ws + (2 * (List.length (List.filter (fun w -> w > 0) ws) - 1))
  in
  let header gr =
    let chosen = List.filter (fun x -> App.group f.p x = gr && chosen x) f.visible in
    I.hcat
      [
        I.string bold (group_name gr);
        (if gr = History then I.empty
         else
           I.string dim
             (Printf.sprintf "   %d chosen, %d ECTS" (List.length chosen)
                (Plan.ects chosen)));
      ]
  in
  let line = function
    | Header gr -> header gr
    | Course x ->
        let lit = Some (code x) = f.m.cursor in
        let back = if lit then lit_bg else A.empty in
        let r = I.hsnap ~align:`Left row_w (row ~back ws (cells x)) in
        let r = if lit then I.(r </> char lit_bg ' ' row_w 1) else r in
        I.(r <|> strip ~back f x)
    | Blank -> I.void 0 1
  in
  let search =
    let query = App.active f.m in
    if f.visible = [] then
      I.(string warn "No matches  / " <|> Filter_syntax.render query.source)
    else if query.source = "" then I.void row_w 1
    else
      I.(
        string strong (Printf.sprintf "%d  / " (List.length f.visible))
        <|> Filter_syntax.render query.source)
  in
  let labels = I.(hsnap ~align:`Left row_w search <|> strip_labels f) in
  let lines = layout f in
  fit w h
    (I.vcat
       (labels
       :: (lines
          |> List.filteri (fun i _ -> i >= f.m.top && i < f.m.top + h - 1)
          |> List.map line)))
