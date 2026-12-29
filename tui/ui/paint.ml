(* Single canonical projection funnel: domain values -> Notty.I.t.
   Every widget and overlay routes course codes, loads, semesters, health, moves,
   prerequisites, filter syntax, and key hints through here so styling and
   highlighting are uniform across the entire application. *)
open Notty
open Course

let code_name c = Code.to_string c

(* ── course code highlighting (single source of truth everywhere) ── *)
let code_attr ?(back = Theme.surface) (f : Frame.t) c =
  if Frame.is_focused_violator f c then
    let kind = Option.value ~default:Frame.Rule (Frame.focused_alert_kind f) in
    Theme.alert_flash_code ~kind f.m.flash_on
  else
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
      Canvas.text ~back (Theme.of_rating e) ("★" ^ Rating.show o ^ "↑" ^ Rating.show e)
  | None, Some e -> Canvas.text ~back (Theme.of_rating e) ("↑" ^ Rating.show e)
  | Some o, Some _ -> Canvas.text ~back (Theme.of_rating o) ("★" ^ Rating.show o)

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

(* explicit future-cap load (only for future cap simulations; never pass history semesters) *)
let cap_load_text ?(show_cap = true) (p : Profile.t) n =
  match (show_cap, p.max_load) with
  | true, Some cap -> Printf.sprintf "%d/%d" n cap
  | _ -> string_of_int n

let cap_load ?(back = Theme.surface) ?(show_cap = true) ?(quiet_ok = false)
    (p : Profile.t) n =
  let attr = Theme.of_load ~quiet_ok ~max:p.max_load n in
  Canvas.text ~back attr (cap_load_text ~show_cap p n)

(* single funnel for a semester's ECTS load: history (≤ now) is uncapped and never red;
   future semesters (> now) are checked against p.max_load *)
let sem_load ?(back = Theme.surface) ?(show_cap = true) ?(quiet_ok = false)
    (p : Profile.t) t n =
  if Profile.is_future p t then cap_load ~back ~show_cap ~quiet_ok p n
  else Canvas.text ~back Theme.dim (string_of_int n)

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
let slot_box_attr (f : Frame.t) ~conflict (e : Week.entry) =
  match conflict with
  | `Focused | `Hard -> Theme.rule_flash_box f.m.flash_on
  | `Soft -> Theme.rule_soft_box
  | `None ->
      if Frame.is_selected f e.code then Theme.of_slot_selected e.kind
      else if e.counted then Theme.of_slot_box e.kind
      else Theme.on Theme.slot_tentative_bg (Theme.on (Theme.of_slot_kind e.kind) Theme.italic)

(* render a filled calendar box of width [w] for [weeks] (detailed) *)
let slot_filled_cell (f : Frame.t) ~term ~width ~continues (e : Week.entry) =
  let conflict = Frame.slot_conflict f term e in
  let selected = Frame.is_selected f e.code in
  let neighbour = Frame.is_neighbour f e.code in
  let attr = slot_box_attr f ~conflict e in
  let prefix =
    match (conflict, selected) with
    | (`Focused | `Hard | `Soft), true -> "≡!"
    | (`Focused | `Hard | `Soft), false -> "!"
    | `None, true -> "≡"
    | `None, false -> ""
  in
  let text =
    if continues then
      match (conflict, selected) with
      | (`Focused | `Hard), _ -> String.concat "" (List.init width (fun _ -> "!"))
      | `None, true -> String.concat "" (List.init width (fun _ -> "≡"))
      | _ -> ""
    else Canvas.truncate width (prefix ^ code_name e.code)
  in
  let text_attr =
    if neighbour && not selected && conflict = `None && text <> "" then
      Theme.on attr Theme.neighbour_emphasis
    else attr
  in
  let label = Canvas.text text_attr text in
  Canvas.line_bg attr width label

(* render an empty calendar cell in [weeks], shading constraint-forbidden zones in amber/orange *)
let slot_empty_filled (f : Frame.t) ~term ~width d hr =
  match Frame.cell_zone f term d [ hr ] with
  | `Focused ->
      let fill = String.concat "" (List.init width (fun _ -> "░")) in
      Canvas.line_bg Theme.rule_zone_focus width (Canvas.text Theme.rule_zone_focus fill)
  | `Ambient ->
      let fill = String.concat "" (List.init width (fun _ -> "·")) in
      Canvas.line_bg Theme.surface width (Canvas.text Theme.rule_zone fill)
  | `None -> I.void width 1

(* render a 2-column double-box glyph for the compressed calendar overview *)
let slot_compact_cell (f : Frame.t) ~term (e : Week.entry) =
  let selected = Frame.is_selected f e.code in
  match Frame.slot_conflict f term e with
  | `Focused | `Hard ->
      Canvas.text (Theme.rule_flash_box f.m.flash_on) (if selected then "≡!" else "!!")
  | `Soft ->
      Canvas.text Theme.rule_soft_box (if selected then "≡!" else "!!")
  | `None ->
      if selected then Canvas.text (Theme.of_slot_selected e.kind) "≡≡"
      else if Frame.is_neighbour f e.code then Canvas.text (Theme.of_slot_kind e.kind) "▓▓"
      else if e.counted then Canvas.text (Theme.of_slot_kind e.kind) "██"
      else Canvas.text (Theme.of_slot_kind e.kind) "░░"

(* Pick the most informative underlying entry to reveal during a clash's OFF phase:
   selected > lecture > lab > exercises, so you can see lectures/labs/exercises beneath clashes. *)
let primary_clash_entry (f : Frame.t) (es : Week.entry list) =
  let rank (e : Week.entry) =
    let sel = if Frame.is_selected f e.code then 0 else 1 in
    let kind_r =
      match e.kind with
      | Slot.Lecture -> 0
      | Slot.Lab -> 1
      | Slot.Exercises -> 2
    in
    (sel, (if e.counted then 0 else 1), kind_r)
  in
  List.hd (List.stable_sort (fun a b -> compare (rank a) (rank b)) es)

(* Render a clashing cell in [weeks]: flashes red ×CODE+1 ON, reveals underlying
   lecture/exercises/lab color box OFF (or amber ×! when inspecting a non-clash rule). *)
let slot_clash_filled (f : Frame.t) ~term ~width ~continues (es : Week.entry list) =
  let has_sel = List.exists (fun (e : Week.entry) -> Frame.is_selected f e.code) es in
  let has_focused_rule =
    List.exists (fun (e : Week.entry) -> Frame.slot_conflict f term e = `Focused) es
  in
  let primary = primary_clash_entry f es in
  if has_focused_rule then
    let attr = Theme.rule_flash_box f.m.flash_on in
    let more = Printf.sprintf "+%d" (List.length es - 1) in
    let base = Canvas.truncate (width - String.length more - 2) (code_name primary.code) in
    Canvas.line_bg attr width (Canvas.text attr ("×!" ^ base ^ more))
  else if f.m.flash_on then
    let attr = if has_sel then Theme.clash_selected else Theme.clash in
    let more = Printf.sprintf "+%d" (List.length es - 1) in
    let prefix = if has_sel then "≡×" else "×" in
    let base =
      Canvas.truncate (width - String.length more - Canvas.text_width prefix)
        (code_name primary.code)
    in
    Canvas.line_bg attr width (Canvas.text attr (prefix ^ base ^ more))
  else
    (* OFF phase: reveal underlying lecture/exercises/lab box so slot types stay visible *)
    slot_filled_cell f ~term ~width ~continues primary

(* Render a clashing 2-col cell in [calendar]: flashes red ×× ON, reveals underlying
   lecture (blue) / exercises (green) / lab (magenta) box OFF! *)
let slot_clash_compact (f : Frame.t) ~term (es : Week.entry list) =
  let has_sel = List.exists (fun (e : Week.entry) -> Frame.is_selected f e.code) es in
  let has_focused_rule =
    List.exists (fun (e : Week.entry) -> Frame.slot_conflict f term e = `Focused) es
  in
  if has_focused_rule then Canvas.text (Theme.rule_flash_box f.m.flash_on) "×!"
  else if f.m.flash_on then
    Canvas.text
      (if has_sel then Theme.clash_selected else Theme.clash)
      (if has_sel then "≡×" else "××")
  else
    let primary = primary_clash_entry f es in
    slot_compact_cell f ~term primary

(* render an empty 2-column cell in [calendar], shading constraint-forbidden zones in amber/orange *)
let slot_empty_compact (f : Frame.t) ~term d hrs =
  match Frame.cell_zone f term d hrs with
  | `Focused -> Canvas.text Theme.rule_zone_focus "░░"
  | `Ambient -> Canvas.text Theme.rule_zone "··"
  | `None -> Canvas.text Theme.dim "··"

let code_legend ?(back = Theme.surface) () =
  let swatch attr label =
    I.(Canvas.text ~back attr "■" <|> Canvas.text ~back Theme.dim (" " ^ label))
  in
  Canvas.hjoin ~sep:(Canvas.space ~back 2)
    [
      swatch Theme.required "required";
      swatch Theme.recommended "recommended";
      swatch Theme.bad "broken";
      swatch Theme.rule_badge "rule";
      Canvas.text ~back Theme.dim_italic "maybe";
      Canvas.text ~back (Theme.on Theme.dim Theme.neighbour_emphasis) "neighbour";
    ]

let slot_legend ?(back = Theme.surface) () =
  let item attr glyph label =
    I.(Canvas.text ~back attr glyph <|> Canvas.text ~back Theme.dim (" " ^ label))
  in
  Canvas.hjoin ~sep:(Canvas.space ~back 2)
    [
      item Theme.slot_lecture "██" "lecture";
      item Theme.slot_exercises "██" "exercises";
      item Theme.slot_lab "██" "lab";
      item Theme.clash "××" "clash";
      item (Theme.rule_flash_box true) "!!" "rule";
      item Theme.slot_lecture_selected "≡≡" "selected";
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
