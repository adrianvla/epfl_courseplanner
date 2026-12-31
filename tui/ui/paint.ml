(* Single canonical projection funnel: domain values -> Notty.I.t.
   Every widget and overlay routes course codes, loads, semesters, health, moves,
   prerequisites, filter syntax, and key hints through here so styling and
   highlighting are uniform across the entire application. *)
open Notty
open Course

let code_name c = Code.to_string c

(* Single canonical course-label funnel: returns the course code by default, or the
   real course title in a fixed-width scrolling marquee when [show_names] is toggled on. *)
let default_name_width = 14

let course_label ?(force_code = false) ?width (f : Frame.t) c =
  if force_code || not f.m.show_names then
    let s = code_name c in
    Option.fold ~none:s ~some:(fun w -> Canvas.truncate w s) width
  else
    let raw =
      match Code.Map.find_opt c f.idx with
      | Some x -> x.info.name
      | None -> code_name c
    in
    let w = Option.value ~default:default_name_width width in
    Canvas.marquee ~width:w ~tick:f.m.tick raw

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

(* DAG arrow glyph for incoming (→CODE) / outgoing (CODE→) prerequisite indicators. *)
let dag_arrow ?(back = Theme.surface) ~emph = function
  | None -> I.empty
  | Some Prereq.Required ->
      let attr = Theme.on back Theme.required in
      Canvas.text (if emph then Theme.emph attr else attr) "→"
  | Some Prereq.Recommended ->
      let attr = Theme.on back Theme.recommended in
      Canvas.text (if emph then Theme.emph attr else attr) "⇢"

(* Single universal course-code funnel: shows →CODE / CODE→ / →CODE→ DAG arrows
   everywhere by default, and switches to marquee course names when [show_names] is on;
   pass [~arrows:false] where an explicit graph edge already sits beside the code, and
   [~force_code:true] where the full course name is already displayed adjacent. *)
let code ?(back = Theme.surface) ?(arrows = true) ?(force_code = false) ?width ?label
    (f : Frame.t) c =
  let s =
    match label with
    | Some raw -> Option.fold ~none:raw ~some:(fun w -> Canvas.truncate w raw) width
    | None -> course_label ~force_code ?width f c
  in
  let core = I.string (code_attr ~back f c) s in
  if (not arrows) || Option.is_some label then core
  else
    let in_k, out_k = Frame.dag_kinds f c in
    let emph = Frame.is_selected f c || Frame.is_neighbour f c in
    I.(dag_arrow ~back ~emph in_k <|> core <|> dag_arrow ~back ~emph out_k)

let course_name ?(back = Theme.surface) ~width (f : Frame.t) (x : Course.t) =
  let attr =
    if (Frame.health_of f (Course.code x)).level = Broken then Theme.bad
    else if counted x then Theme.plain
    else Theme.dim
  in
  let text =
    if f.m.show_names then Canvas.marquee ~width ~tick:f.m.tick x.info.name
    else Canvas.truncate width x.info.name
  in
  Canvas.text ~back attr text

let choice ?(back = Theme.surface) (x : Course.t) =
  Canvas.text ~back (Theme.of_choice x.choice) (Course.choice_label x.choice)

let choice_mode = function
  | Want { pin = Some _; sure = true } -> "pinned"
  | Want { pin = Some _; sure = false } -> "pinned, maybe (+0)"
  | Want { pin = None; sure = true } -> "auto"
  | Want { pin = None; sure = false } -> "auto, maybe (+0)"
  | Out -> "candidate"
  | Took _ -> "taken"

let grade_badge ?(back = Theme.surface) (f : Frame.t) (x : Course.t) =
  match Code.Map.find_opt (Course.code x) f.grades with
  | None -> None
  | Some g ->
      let attr = Theme.of_grade_outcome (Grade.outcome f.grades f.cs x) in
      let suffix = match x.choice with Took _ -> "" | _ -> "*" in
      let attr = match x.choice with Took _ -> attr | _ -> Theme.on attr Theme.italic in
      Some (Canvas.text ~back attr (Grade.show g ^ suffix))

let health_mark ?(back = Theme.surface) (f : Frame.t) (x : Course.t) =
  let h = Frame.health_of f (Course.code x) in
  match (h.level, h.via) with
  | Broken, [] -> Canvas.text ~back Theme.bad "✗"
  | Broken, _ -> Canvas.text ~back Theme.bad "⊘"
  | Shaky, _ -> Canvas.text ~back Theme.warn "!"
  | Ok, _ when Code.Map.mem (Course.code x) f.st.notes -> Canvas.text ~back Theme.warn "?"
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
  let tag =
    match x.counts.level with
    | Category.Bachelor -> "BA"
    | Category.Master -> "MA"
    | Category.Extra -> "HP"
  in
  Canvas.text ~back Theme.dim tag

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
    || Code.Map.mem c f.equivs
    || (not (Code.Map.mem c f.idx))
    || Check.taken_at f.idx c <> None
  in
  match Check.taken_at f.idx (Course.code x) with
  | Some _ ->
      if Check.met ~equivs:f.equivs f.idx f.w.assumed e then Canvas.text ~back Theme.good " ✓"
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
            code ~back ~arrows:false f c;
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
  I.hcat
    [ Canvas.text ~back (Theme.of_prereq_kind e.kind) "→ "; code ~back ~arrows:false f e.after ]

(* Single caret-rendered plain text input funnel (shared by Grade & Equiv popups). *)
let text_input ?(back = Theme.popup_bg) ~prefix ~width (e : Text_input.t) =
  let avail = max 1 (width - Canvas.text_width prefix) in
  let before = String.sub e.text 0 e.caret in
  let skip = max 0 (Canvas.text_width before - avail + 1) in
  let body =
    if e.caret < String.length e.text then
      let j = Text_input.next_boundary e.text e.caret in
      I.hcat
        [
          Canvas.text ~back Theme.plain (String.sub e.text 0 e.caret);
          Canvas.text ~back Theme.caret_style (String.sub e.text e.caret (j - e.caret));
          Canvas.text ~back Theme.plain (String.sub e.text j (String.length e.text - j));
        ]
    else I.(Canvas.text ~back Theme.plain e.text <|> Canvas.text ~back Theme.caret_style " ")
  in
  I.(Canvas.text ~back Theme.accent_bold prefix <|> I.hcrop skip 0 body)

(* a multi-line editor box: soft-wrapped rows, scrolled so the caret's row is in view;
   [placeholder] shows dimmed while the buffer is empty *)
let text_area ?(back = Theme.popup_bg) ?(placeholder = "") ~width ~height (e : Text_area.t) =
  let width = max 2 width in
  (* one column stays free for a caret at a row's end *)
  let rows = Text_area.rows ~measure:Canvas.text_width ~width:(width - 1) e.text in
  let cr = Text_area.caret_row rows e.caret in
  let top = max 0 (cr - height + 1) in
  let draw_row i (a, b) =
    let seg x y = Canvas.text ~back Theme.plain (String.sub e.text x (y - x)) in
    let img =
      if i <> cr then seg a b
      else if e.caret < b then
        let j = Text_input.next_boundary e.text e.caret in
        I.hcat
          [ seg a e.caret; Canvas.text ~back Theme.caret_style (String.sub e.text e.caret (j - e.caret)); seg j b ]
      else I.(seg a b <|> Canvas.text ~back Theme.caret_style " ")
    in
    I.hsnap ~align:`Left width img
  in
  let shown =
    if e.text = "" && placeholder <> "" then
      [ I.hsnap ~align:`Left width I.(Canvas.text ~back Theme.caret_style " " <|> Canvas.text ~back Theme.dim placeholder) ]
    else List.filteri (fun i _ -> i >= top && i < top + height) (List.mapi draw_row rows)
  in
  let blank = Canvas.text ~back Theme.plain (String.make width ' ') in
  I.vcat (shown @ List.init (max 0 (height - List.length shown)) (fun _ -> blank))

(* ── filter syntax highlighting (single funnel for input, suggestions, examples, bar) ── *)
let filter_expr ?(back = Theme.surface) ?caret ?force_kind text =
  let paint (t : Expr_lexer.token) =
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
  let body = I.hcat (List.map paint (Expr_lexer.tokens text)) in
  if caret = Some (String.length text) then
    I.(body <|> Canvas.text ~back Theme.caret_style " ")
  else body

(* ── weekly calendar cell functor (single semantic funnel -> Compact_cell & Detailed_cell) ── *)
let slot_box_attr (f : Frame.t) ~conflict (e : Week.entry) =
  match conflict with
  | `Focused | `Hard -> Theme.rule_flash_box f.m.flash_on
  | `Soft -> Theme.rule_soft_box
  | `None ->
      if Frame.is_selected f e.code then Theme.of_slot_selected e.kind
      else if e.counted then Theme.of_slot_box e.kind
      else Theme.on Theme.slot_tentative_bg (Theme.on (Theme.of_slot_kind e.kind) Theme.italic)

(* Partition [total] columns into [n] non-empty widths summing exactly to [total]. *)
let split_widths total n =
  let base = max 1 (total / n) in
  let rem = max 0 (total - (base * n)) in
  List.init n (fun i -> base + if i < rem then 1 else 0)

module type CELL_TARGET = sig
  type ctx

  val preview : Frame.t -> ctx -> Frame.preview_kind -> Course.t -> image
  val clash :
    Frame.t -> ctx -> entries:(Week.entry * Frame.conflict) list -> focused_rule:bool -> image
  val occupied : Frame.t -> ctx -> conflict:Frame.conflict -> Week.entry -> image
  val empty : Frame.t -> ctx -> Frame.zone -> image
end

module Make_calendar_cell (T : CELL_TARGET) = struct
  let draw (f : Frame.t) ~term ~here ~ctx d hrs =
    match Frame.classify_cell f term here d hrs with
    | Cell_preview { kind; course } -> T.preview f ctx kind course
    | Cell_clash { entries; focused_rule } -> T.clash f ctx ~entries ~focused_rule
    | Cell_occupied { entry; conflict } -> T.occupied f ctx ~conflict entry
    | Cell_empty zone -> T.empty f ctx zone
end

module Compact_target : CELL_TARGET with type ctx = unit = struct
  type ctx = unit

  let preview _ () (kind : Frame.preview_kind) _ =
    match kind with
    | Preview_clash -> Canvas.text Theme.clash "×?"
    | Preview_rule -> Canvas.text (Theme.rule_flash_box true) "!?"
    | Preview_clean k -> Canvas.text (Theme.of_slot_kind k) "▒▒"

  let occupied f () ~conflict (e : Week.entry) =
    let selected = Frame.is_selected f e.code in
    match conflict with
    | `Focused | `Hard ->
        Canvas.text (Theme.rule_flash_box f.m.flash_on) (if selected then "≡!" else "!!")
    | `Soft -> Canvas.text Theme.rule_soft_box (if selected then "≡!" else "!!")
    | `None ->
        if selected then Canvas.text (Theme.of_slot_selected e.kind) "≡≡"
        else if Frame.is_neighbour f e.code then Canvas.text (Theme.of_slot_kind e.kind) "▓▓"
        else if e.counted then Canvas.text (Theme.of_slot_kind e.kind) "██"
        else Canvas.text (Theme.of_slot_kind e.kind) "░░"

  let clash f () ~entries ~focused_rule =
    let has_sel = List.exists (fun ((e : Week.entry), _) -> Frame.is_selected f e.code) entries in
    if focused_rule then Canvas.text (Theme.rule_flash_box f.m.flash_on) "×!"
    else if f.m.flash_on then
      Canvas.text
        (if has_sel then Theme.clash_selected else Theme.clash)
        (if has_sel then "≡×" else "××")
    else
      let e, conflict = List.hd entries in
      occupied f () ~conflict e

  let empty _ () = function
    | `Focused -> Canvas.text Theme.rule_zone_focus "░░"
    | `Ambient -> Canvas.text Theme.rule_zone "··"
    | `None -> Canvas.text Theme.dim "··"
end

type detailed_ctx = { width : int; continues : Week.entry -> bool }

module Detailed_target : CELL_TARGET with type ctx = detailed_ctx = struct
  type ctx = detailed_ctx

  let preview f ctx (kind : Frame.preview_kind) course =
    let attr, bg, prefix =
      match kind with
      | Preview_clash -> (Theme.clash, Theme.clash, "×?")
      | Preview_rule ->
          let a = Theme.rule_flash_box true in
          (a, a, "!?")
      | Preview_clean k -> (Theme.of_slot_kind k, Theme.surface, "▒")
    in
    let pw = Canvas.text_width prefix in
    let cname = course_label ~width:(max 0 (ctx.width - pw)) f (Course.code course) in
    Canvas.line_bg bg ctx.width (Canvas.text attr (Canvas.truncate ctx.width (prefix ^ cname)))

  let occupied f ctx ~conflict (e : Week.entry) =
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
      if ctx.continues e then
        match (conflict, selected) with
        | (`Focused | `Hard), _ -> String.concat "" (List.init ctx.width (fun _ -> "!"))
        | `None, true -> String.concat "" (List.init ctx.width (fun _ -> "≡"))
        | _ -> ""
      else
        let pw = Canvas.text_width prefix in
        let cname = course_label ~width:(max 0 (ctx.width - pw)) f e.code in
        Canvas.truncate ctx.width (prefix ^ cname)
    in
    let text_attr =
      if neighbour && not selected && conflict = `None && text <> "" then
        Theme.on attr Theme.neighbour_emphasis
      else attr
    in
    Canvas.line_bg attr ctx.width (Canvas.text text_attr text)

  let clash f ctx ~entries ~focused_rule =
    let codes = List.map fst entries in
    let n = List.length entries in
    let has_sel = List.exists (fun (e : Week.entry) -> Frame.is_selected f e.code) codes in
    let side_by_side attr_of prefix_of =
      if n <= 1 || ctx.width < n * 2 then
        let joined =
          String.concat "×" (List.map (fun (e : Week.entry) -> course_label f e.code) codes)
        in
        let e0 = List.hd codes in
        let attr = attr_of e0 in
        Canvas.line_bg attr ctx.width
          (Canvas.text attr (Canvas.truncate ctx.width (prefix_of e0 ^ joined)))
      else
        let ws = split_widths ctx.width n in
        I.hcat
          (List.map2
             (fun (e : Week.entry) sw ->
               let attr = attr_of e in
               let pfx = prefix_of e in
               let lbl = course_label ~width:(max 0 (sw - Canvas.text_width pfx)) f e.code in
               Canvas.line_bg attr sw (Canvas.text attr (Canvas.truncate sw (pfx ^ lbl))))
             codes ws)
    in
    if focused_rule then
      side_by_side (fun _ -> Theme.rule_flash_box f.m.flash_on) (fun _ -> "×!")
    else if f.m.flash_on then
      let attr = if has_sel then Theme.clash_selected else Theme.clash in
      let joined =
        "×" ^ String.concat "×" (List.map (fun (e : Week.entry) -> course_label f e.code) codes)
      in
      if Canvas.text_width joined <= ctx.width then
        Canvas.line_bg attr ctx.width (Canvas.text attr joined)
      else side_by_side (fun _ -> attr) (fun _ -> "×")
    else if n <= 1 || ctx.width < n * 2 then
      let e, conflict = List.hd entries in
      occupied f ctx ~conflict e
    else
      let ws = split_widths ctx.width n in
      I.hcat
        (List.map2
           (fun (e, conflict) sw ->
             occupied f { width = sw; continues = (fun _ -> false) } ~conflict e)
           entries ws)

  let empty _ ctx = function
    | `Focused ->
        let fill = String.concat "" (List.init ctx.width (fun _ -> "░")) in
        Canvas.line_bg Theme.rule_zone_focus ctx.width (Canvas.text Theme.rule_zone_focus fill)
    | `Ambient ->
        let fill = String.concat "" (List.init ctx.width (fun _ -> "·")) in
        Canvas.line_bg Theme.surface ctx.width (Canvas.text Theme.rule_zone fill)
    | `None -> I.void ctx.width 1
end

module Compact_cell = Make_calendar_cell (Compact_target)
module Detailed_cell = Make_calendar_cell (Detailed_target)

let code_legend ?(back = Theme.surface) () =
  let swatch attr glyph label =
    I.(Canvas.text ~back attr glyph <|> Canvas.text ~back Theme.dim (" " ^ label))
  in
  Canvas.hjoin ~sep:(Canvas.space ~back 2)
    [
      swatch Theme.required "──→" "required";
      swatch Theme.recommended "┄┄⇢" "recommended";
      swatch Theme.bad "──✗" "unmet";
      swatch Theme.dim "→C / C→" "prereq / unlocks";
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
      item Theme.slot_lecture "▒▒" "preview";
    ]

(* ── unified Plan_constraint status badge & Week.clash_span formatters ── *)
let eval_status_badge (f : Frame.t) ~flash (ev : Plan_constraint.eval) =
  let kind = if Plan_constraint.is_clash_rule ev.rule then Frame.Clash else Frame.Rule in
  match ev.status with
  | Satisfied -> ("✓", Theme.good)
  | Disabled -> ("·", Theme.dim)
  | Advisory | Violated ->
      let glyph =
        if kind = Frame.Clash then "×"
        else if ev.rule.hard then "✗"
        else "!"
      in
      let attr =
        if flash then Theme.alert_flash_code ~kind f.m.flash_on
        else if ev.status = Violated then Theme.bad
        else Theme.warn
      in
      (glyph, attr)

let clash_span ?sem (f : Frame.t) (sp : Week.clash_span) =
  let prefix =
    match sem with
    | Some t ->
        Printf.sprintf "%s %s %d–%d: " (sem_text ~form:`Short f.p t)
          (Slot.day_name sp.day) sp.start sp.stop
    | None -> Printf.sprintf "%s %d–%d  " (Slot.day_name sp.day) sp.start sp.stop
  in
  let prefix_attr = if Option.is_some sem then Theme.dim else Theme.bad in
  I.hcat
    [
      Canvas.text prefix_attr prefix;
      Canvas.hjoin ~sep:(Canvas.text Theme.bad " × ") (List.map (code f) sp.codes);
    ]

(* ── per-course constraint row for `inspector` (projects Constraint_query.course_row) ── *)
let course_constraint_cells ?(back = Theme.surface) (r : Constraint_query.course_row) =
  let mark, stat_attr =
    match r.status with
    | Satisfied -> ("✓", Theme.good)
    | Advisory -> ("!", Theme.warn)
    | Violated -> ("✗", Theme.bad)
    | Disabled -> ("·", Theme.dim)
  in
  let kind_tag, kind_attr = if r.hard then ("hard", Theme.accent) else ("soft", Theme.dim) in
  let detail_attr = if r.status = Satisfied then Theme.dim else stat_attr in
  [
    Canvas.Table.text ~back ~attr:stat_attr mark;
    Canvas.Table.text ~back ~attr:kind_attr kind_tag;
    Canvas.Table.cell (filter_expr ~back r.formula);
    Canvas.Table.text ~back ~attr:detail_attr r.detail;
  ]

(* ── universal cursor row highlight & pointer (single funnel for all lists) ── *)
let row_bg ~back ~focused ~selected =
  if selected then Theme.cursor_bg ~focused else back

let pointer ~focused ~selected =
  if selected && focused then ("▸", Theme.accent_bold)
  else if selected then ("▹", Theme.dim)
  else (" ", Theme.dim)

(* ── keybinding hints (single funnel for status bar and all popups) ── *)
let key_hint ?(back = Theme.surface) k desc =
  I.(Canvas.text ~back Theme.strong k <|> Canvas.text ~back Theme.dim (" " ^ desc))
