(* Single canonical projection funnel: domain values -> Notty.I.t.
   Every widget and overlay routes course codes, loads, semesters, health, moves,
   prerequisites, filter syntax, and key hints through here so styling and
   highlighting are uniform across the entire application. *)
open Notty
open Course

let code_name c = Code.to_string c

(* ── course code highlighting (single source of truth everywhere) ── *)
let code_attr ?(back = Theme.surface) (f : Frame.t) c =
  let base =
    match ((Frame.health_of f c).level, Code.Map.find_opt c f.idx) with
    | Broken, _ -> Theme.bad
    | _, None -> Theme.dim
    | _, Some x when not (counted x) -> (
        match Prereq.role f.w.prereqs c with
        | Some k -> Theme.on (Theme.of_prereq_kind k) Theme.italic
        | None -> Theme.dim_italic)
    | _ ->
        Option.fold ~none:Theme.plain ~some:Theme.of_prereq_kind (Prereq.role f.w.prereqs c)
  in
  if Frame.is_selected f c then Theme.on base Theme.selected_emphasis
  else if Frame.is_neighbour f c then
    Theme.on (Theme.on back base) Theme.neighbour_emphasis
  else Theme.on back base

let code ?(back = Theme.surface) ?width ?label (f : Frame.t) c =
  let raw = Option.value ~default:(code_name c) label in
  let s = Option.fold ~none:raw ~some:(fun w -> Canvas.truncate w raw) width in
  I.string (code_attr ~back f c) s

let course_name ?(back = Theme.surface) ~width (f : Frame.t) (x : Course.t) =
  let attr =
    if (Frame.health_of f (Course.code x)).level = Broken then Theme.bad
    else if counted x then Theme.plain
    else Theme.dim
  in
  Canvas.text ~back attr (Canvas.truncate width x.info.name)

let choice ?(back = Theme.surface) (x : Course.t) =
  Canvas.text ~back (Theme.of_choice x.choice) (Course.choice_label x.choice)

let choice_mode = function
  | Want { pin = Some _; sure = true } -> "pinned"
  | Want { pin = Some _; sure = false } -> "pinned, maybe (+0)"
  | Want { pin = None; sure = true } -> "auto"
  | Want { pin = None; sure = false } -> "auto, maybe (+0)"
  | Out -> "candidate"
  | Took (_, Passed) -> "passed"
  | Took (_, Pending) -> "pending"
  | Took (_, Failed) -> "failed"

let health_mark ?(back = Theme.surface) (f : Frame.t) (x : Course.t) =
  let h = Frame.health_of f (Course.code x) in
  match (h.level, h.via) with
  | Broken, [] -> Canvas.text ~back Theme.bad "✗"
  | Broken, _ -> Canvas.text ~back Theme.bad "⊘"
  | Shaky, _ -> Canvas.text ~back Theme.warn "!"
  | Ok, _ when Code.Map.mem (Course.code x) f.w.notes -> Canvas.text ~back Theme.warn "?"
  | Ok, _ -> Canvas.text ~back Theme.plain " "

let rating ?(back = Theme.surface) (f : Frame.t) (x : Course.t) =
  let own = Code.Map.find_opt (Course.code x) f.st.ratings in
  match (own, World.interest f.w f.st (Course.code x)) with
  | _, None -> I.empty
  | Some o, Some e when e > o ->
      Canvas.text ~back (Theme.of_rating e) (Rating.show o ^ "↑" ^ Rating.show e)
  | None, Some e -> Canvas.text ~back (Theme.of_rating e) ("↑" ^ Rating.show e)
  | Some o, Some _ -> Canvas.text ~back (Theme.of_rating o) (Rating.show o)

let level ?(back = Theme.surface) (x : Course.t) =
  Canvas.text ~back Theme.dim (if is_master x then "MA" else "BA")

(* ── semesters & loads ── *)
let sem_text ?(form = `Short) p t =
  match form with
  | `Short -> Profile.short_tag p t
  | `Tag -> Profile.tag p t
  | `Full -> Printf.sprintf "%s %s" (Profile.tag p t) (Sem.to_string t)

let sem ?(back = Theme.surface) ?(form = `Short) ?(attr = Theme.dim) p t =
  Canvas.text ~back attr (sem_text ~form p t)

let sem_opt ?(back = Theme.surface) ?(form = `Short) ?(attr = Theme.dim) p = function
  | Some t -> sem ~back ~form ~attr p t
  | None -> Canvas.text ~back Theme.bad "unplaced"

let load ?(back = Theme.surface) ?(show_cap = true) ?(quiet_ok = false) (p : Profile.t) n =
  let attr = Theme.of_load ~quiet_ok ~max:p.max_load n in
  let s =
    if show_cap then Printf.sprintf "%d/%d" n p.max_load else string_of_int n
  in
  Canvas.text ~back attr s

(* ── diagnostics, moves & prerequisites ── *)
let problem ?(back = Theme.surface) (pr : Check.problem) =
  Canvas.text ~back (Theme.of_severity pr.severity) pr.text

let move ?(back = Theme.surface) (f : Frame.t) (m : Placement.move) =
  let arrow_attr = if m.next = None then Theme.bad else Theme.warn in
  I.hcat
    [
      code ~back f m.course;
      Canvas.space ~back 1;
      sem_opt ~back ~attr:Theme.dim f.p m.previous;
      Canvas.text ~back arrow_attr "→";
      sem_opt ~back ~attr:arrow_attr f.p m.next;
    ]

let prereq_mark ?(back = Theme.surface) (f : Frame.t) (x : Course.t) (e : Prereq.edge) =
  let available c =
    Code.Set.mem c f.w.assumed
    || (not (Code.Map.mem c f.idx))
    || Check.taken_at f.idx c <> None
  in
  match Check.taken_at f.idx (Course.code x) with
  | Some _ ->
      if Check.met f.idx f.w.assumed e then Canvas.text ~back Theme.good " ✓"
      else Canvas.text ~back Theme.bad " ✗"
  | None ->
      if List.exists available e.before then Canvas.text ~back Theme.good " ✓"
      else Canvas.text ~back Theme.warn " ✗"

let prereq_incoming ?(back = Theme.surface) (f : Frame.t) (x : Course.t) (e : Prereq.edge)
    =
  let alt c =
    match Code.Map.find_opt c f.idx with
    | Some y ->
        I.hcat
          [
            code ~back f c;
            (match slot y with
            | Some t -> I.(Canvas.space ~back 1 <|> sem ~back f.p t)
            | None -> I.empty);
          ]
    | None -> Canvas.text ~back Theme.dim (code_name c)
  in
  I.hcat
    [
      Canvas.text ~back (Theme.of_prereq_kind e.kind) "← ";
      Canvas.hjoin ~sep:(Canvas.text ~back Theme.dim " or ") (List.map alt e.before);
      prereq_mark ~back f x e;
    ]

let prereq_outgoing ?(back = Theme.surface) (f : Frame.t) (e : Prereq.edge) =
  I.hcat [ Canvas.text ~back (Theme.of_prereq_kind e.kind) "→ "; code ~back f e.after ]

(* ── filter syntax highlighting (single funnel for input, suggestions, examples, bar) ── *)
let filter_expr ?(back = Theme.surface) ?caret ?force_kind text =
  let paint (t : Filter_syntax.token) =
    let kind = Option.value ~default:t.kind force_kind in
    let attr = Theme.on back (Theme.of_token kind t.word) in
    match caret with
    | Some i when t.start <= i && i < t.stop ->
        let j = i + Uchar.utf_decode_length (String.get_utf_8_uchar text i) in
        I.hcat
          [
            Canvas.text attr (String.sub text t.start (i - t.start));
            Canvas.text (Theme.on attr Theme.caret_style) (String.sub text i (j - i));
            Canvas.text attr (String.sub text j (t.stop - j));
          ]
    | _ -> Canvas.text attr t.word
  in
  let body = I.hcat (List.map paint (Filter_syntax.tokens text)) in
  if caret = Some (String.length text) then
    I.(body <|> Canvas.text ~back Theme.caret_style " ")
  else body

(* ── weekly calendar slot styling (single funnel for detailed + compact calendars) ── *)
let slot_attr ?(back = Theme.surface) (f : Frame.t) (e : Week.entry) =
  let base =
    let k = Theme.of_slot_kind e.kind in
    if e.counted then k else Theme.on k Theme.italic
  in
  if Frame.is_selected f e.code then Theme.on base Theme.selected_emphasis
  else if Frame.is_neighbour f e.code then
    Theme.on (Theme.on back base) Theme.neighbour_emphasis
  else Theme.on back base

let slot_legend ?(back = Theme.surface) () =
  let item attr label =
    I.(Canvas.text ~back attr "■" <|> Canvas.text ~back Theme.dim (" " ^ label))
  in
  Canvas.hjoin ~sep:(Canvas.space ~back 2)
    [
      item Theme.slot_lecture "lecture";
      item Theme.slot_exercises "exercises";
      item Theme.slot_lab "lab";
      item Theme.clash "clash";
    ]

(* ── formal constraint row (single funnel for course + global solver constraints) ── *)
let constraint_cells ?(back = Theme.surface) (c : Constraint.t) =
  let mark =
    match c.status with
    | Satisfied -> "✓"
    | Advisory -> "!"
    | Violated -> "✗"
  in
  let kind_tag =
    match c.kind with
    | Hard -> "hard"
    | Soft -> "soft"
  in
  let stat_attr = Theme.of_constraint_status c.status in
  let detail_attr =
    match c.status with
    | Satisfied -> Theme.dim
    | Advisory | Violated -> stat_attr
  in
  [
    Canvas.Table.text ~back ~attr:stat_attr mark;
    Canvas.Table.text ~back ~attr:(Theme.of_constraint_kind c.kind) kind_tag;
    Canvas.Table.text ~back ~attr:Theme.plain c.formula;
    Canvas.Table.text ~back ~attr:detail_attr c.detail;
  ]

(* ── keybinding hints (single funnel for status bar and all popups) ── *)
let key_hint ?(back = Theme.surface) k desc =
  I.(Canvas.text ~back Theme.strong k <|> Canvas.text ~back Theme.dim (" " ^ desc))
