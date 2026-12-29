open Notty
open Course

(* ══ unified weekly calendars: detailed full-screen (weeks) + compressed overview (calendar)
   Both projections route every slot through Paint.slot_filled_cell / Paint.slot_compact_cell
   and Paint.slot_legend so lecture (blue), exercises (green), lab (magenta), clash (red),
   and striped selected blocks (≡) behave identically everywhere. ══ *)

(* ── shared semester header helper ── *)
let sem_header ?(compact = false) (f : Frame.t) t here =
  let total = Plan.sem_ects f.cs t in
  let n_clashes = List.length (Week.clash_spans here) in
  let sem_hit = Frame.is_focused_semester f t in
  let tag_attr =
    if sem_hit then Theme.rule_flash_code f.m.flash_on else Theme.bold
  in
  if compact then
    let tag = Paint.sem ~form:`Short ~attr:tag_attr f.p t in
    let ects =
      if sem_hit then
        Canvas.text (Theme.rule_flash_code f.m.flash_on) (string_of_int total)
      else Paint.sem_load ~show_cap:false ~quiet_ok:true f.p t total
    in
    let clash_badge =
      if n_clashes = 0 then I.empty
      else Canvas.text Theme.bad (Printf.sprintf " !%d" n_clashes)
    in
    I.(tag <|> Canvas.space 1 <|> ects <|> clash_badge)
  else
    let suffix = if Profile.is_future f.p t then " ECTS" else " ECTS · taken" in
    I.hcat
      [
        Paint.sem ~form:`Full ~attr:tag_attr f.p t;
        Canvas.space 2;
        Paint.sem_load ~show_cap:true ~quiet_ok:true f.p t total;
        Canvas.text Theme.dim suffix;
      ]

(* ── 1. Detailed semester view (used by `weeks` layout): filled colored boxes ── *)
let detailed_cell (f : Frame.t) t here col_w d hr =
  let box_w = max 2 (col_w - 1) in
  let es = Week.cell here d hr in
  if Week.clash es then
    let has_sel = List.exists (fun (e : Week.entry) -> Frame.is_selected f e.code) es in
    let has_rule =
      List.exists (fun (e : Week.entry) -> Frame.slot_conflict f t e = `Focused) es
    in
    let attr =
      if has_rule then Theme.rule_flash_box f.m.flash_on
      else if has_sel then Theme.clash_selected
      else Theme.clash
    in
    let more = Printf.sprintf "+%d" (List.length es - 1) in
    let prefix = if has_rule then "×!" else if has_sel then "≡" else "" in
    let base =
      Canvas.truncate (box_w - String.length more - Canvas.text_width prefix)
        (Paint.code_name (List.hd es).code)
    in
    let label = Canvas.text attr (prefix ^ base ^ more) in
    I.(Canvas.line_bg attr box_w label <|> void (col_w - box_w) 1)
  else
    match es with
    | [] ->
        I.(Paint.slot_empty_filled f ~term:t ~width:box_w d hr <|> void (col_w - box_w) 1)
    | e :: _ ->
        let continues = Week.continues here d hr e in
        I.(
          Paint.slot_filled_cell f ~term:t ~width:box_w ~continues e
          <|> void (col_w - box_w) 1)

let day_end = 19

let mini_week (f : Frame.t) t w h =
  let here = Week.of_semester f.cs t in
  let hours = Week.hours ~until:day_end here in
  let col_w = max 3 ((w - 3) / 5) in
  let title = sem_header ~compact:false f t here in
  let days =
    I.hcat
      (I.void 3 1
      :: List.map
           (fun d -> I.hsnap ~align:`Left col_w (Canvas.text Theme.dim (Slot.day_name d)))
           Slot.days)
  in
  let rows =
    List.map
      (fun hr ->
        I.hcat
          (I.hsnap ~align:`Right 2 (Canvas.text Theme.dim (string_of_int hr))
          :: I.void 1 1
          :: List.map (fun d -> detailed_cell f t here col_w d hr) Slot.days))
      hours
  in
  let clash_line (sp : Week.clash_span) =
    I.hcat
      [
        Canvas.text Theme.bad
          (Printf.sprintf "%s %d–%d  " (Slot.day_name sp.day) sp.start sp.stop);
        Canvas.hjoin ~sep:(Canvas.text Theme.bad " × ") (List.map (Paint.code f) sp.codes);
      ]
  in
  let spans = Week.clash_spans here in
  let untimed = Week.untimed here in
  let foot =
    (if spans = [] then [ Canvas.text Theme.good "no clashes" ]
     else List.map clash_line spans)
    @
    match untimed with
    | [] -> []
    | l ->
        [
          I.hcat
            [
              Canvas.text Theme.dim "no timetable: ";
              Canvas.hjoin ~sep:(Canvas.text Theme.dim ", ")
                (List.map (fun x -> Paint.code f (code x)) l);
            ];
        ]
  in
  Canvas.fit w h (I.vcat ((title :: days :: rows) @ foot))

let weeks (f : Frame.t) w h =
  let legend = Paint.slot_legend () in
  let body_h = max 0 (h - 1) in
  let span = Profile.span f.p in
  let years = List.sort_uniq compare (List.map Sem.academic_year span) in
  let cols = max 1 (List.length years) in
  let cw = w / cols and rh = body_h / 2 in
  let at year season =
    List.find_opt
      (fun (t : Sem.t) -> Sem.academic_year t = year && t.season = season)
      span
  in
  let pane year season =
    match at year season with
    | Some t -> I.(mini_week f t (cw - 3) rh <|> void 3 rh)
    | None -> I.void cw rh
  in
  let grid =
    I.vcat
      [
        I.hcat (List.map (fun y -> pane y Sem.Autumn) years);
        I.hcat (List.map (fun y -> pane y Sem.Spring) years);
      ]
  in
  Canvas.fit w h I.(legend <-> grid)

(* ── 2. Compressed calendar overview (for the normal `planner` panel): double boxes ── *)
let day_two = function
  | Slot.Mon -> "Mo"
  | Slot.Tue -> "Tu"
  | Slot.Wed -> "We"
  | Slot.Thu -> "Th"
  | Slot.Fri -> "Fr"

(* optional preview slot for an unchosen selected course in an eligible semester *)
let candidate_preview (f : Frame.t) t d hrs =
  match f.selected with
  | Some x when x.choice = Out && possible f.p x t ->
      List.find_opt
        (fun (s : Slot.t) -> List.exists (fun hr -> Slot.covers s d hr) hrs)
        x.info.slots
  | _ -> None

let compact_cell (f : Frame.t) t here d hrs =
  let es = List.concat_map (fun hr -> Week.cell here d hr) hrs in
  let has_clash = List.exists (fun hr -> Week.clash (Week.cell here d hr)) hrs in
  let preview = candidate_preview f t d hrs in
  if has_clash then
    let has_sel = List.exists (fun (e : Week.entry) -> Frame.is_selected f e.code) es in
    let has_rule =
      List.exists (fun (e : Week.entry) -> Frame.slot_conflict f t e = `Focused) es
    in
    if has_rule then Canvas.text (Theme.rule_flash_box f.m.flash_on) "×!"
    else
      Canvas.text
        (if has_sel then Theme.clash_selected else Theme.clash)
        (if has_sel then "≡×" else "××")
  else
    match (es, preview) with
    | _ :: _, Some _ when List.exists (fun (x : Week.entry) -> x.counted) es ->
        (* candidate course would clash with an existing counted slot here *)
        Canvas.text Theme.clash "≡×"
    | [], Some s ->
        let would_violate =
          List.exists
            (fun (ev : Plan_constraint.eval) ->
              Plan_constraint.slot_time_violates f.p f.idx t s ev.rule)
            f.constraints
        in
        if would_violate then Canvas.text Theme.rule_soft_box "≡!"
        else Canvas.text (Theme.of_slot_selected s.kind) "≡≡"
    | [], None -> Paint.slot_empty_compact f ~term:t d hrs
    | _ ->
        let pick pred = List.find_opt pred es in
        let chosen_e =
          match pick (fun e -> Frame.slot_conflict f t e = `Focused) with
          | Some e -> e
          | None -> (
              match pick (fun e -> Frame.is_selected f e.code) with
              | Some e -> e
              | None -> (
                  match pick (fun e -> Frame.slot_conflict f t e <> `None) with
                  | Some e -> e
                  | None -> (
                      match pick (fun e -> e.counted) with
                      | Some e -> e
                      | None -> List.hd es)))
        in
        Paint.slot_compact_cell f ~term:t chosen_e

(* 5 days × 2 cols = 10 cols + 1 col gap between semesters (fits 7 semesters in 1 row) *)
let tile_w = 11

let compact_tile (f : Frame.t) hour_bins t =
  let here = Week.of_semester f.cs t in
  let header = I.hsnap ~align:`Left tile_w (sem_header ~compact:true f t here) in
  let days =
    I.hsnap ~align:`Left tile_w
      (I.hcat (List.map (fun d -> Canvas.text Theme.dim (day_two d)) Slot.days))
  in
  let rows =
    List.map
      (fun hrs ->
        I.hsnap ~align:`Left tile_w
          (I.hcat (List.map (fun d -> compact_cell f t here d hrs) Slot.days)))
      hour_bins
  in
  I.vcat (header :: days :: rows)

let rec chunk n = function
  | [] -> []
  | xs ->
      let rec take k acc = function
        | [] -> (List.rev acc, [])
        | rest when k <= 0 -> (List.rev acc, rest)
        | y :: rest -> take (k - 1) (y :: acc) rest
      in
      let hd, tl = take n [] xs in
      hd :: chunk n tl

let overview_hours (f : Frame.t) =
  let future_courses =
    List.concat_map (Week.of_semester f.cs) (Profile.future f.p)
  in
  Week.hours ~until:day_end future_courses

(* group hours into the finest uniform bins that fit within [max_rows] rows,
   so late hours (e.g. 18:00–19:00) are never clipped even on tiny screens *)
let bin_hours ~max_rows hours =
  let n = List.length hours in
  if n = 0 || max_rows <= 0 then []
  else
    let step = max 1 ((n + max_rows - 1) / max_rows) in
    chunk step hours

let overview_grid_height n_rows n_bins =
  1 + (n_rows * (2 + n_bins)) + max 0 (n_rows - 1)

let overview_desired_height (f : Frame.t) w =
  let terms = Profile.future f.p in
  let per_row = max 1 ((w - 3) / tile_w) in
  let n_rows = max 1 (List.length (chunk per_row terms)) in
  overview_grid_height n_rows (List.length (overview_hours f))

let overview_rendered_height (f : Frame.t) w avail_h =
  if w < 10 || avail_h < 3 then avail_h
  else
    let terms = Profile.future f.p in
    let per_row = max 1 ((w - 3) / tile_w) in
    let n_rows = max 1 (List.length (chunk per_row terms)) in
    let avail_per_row = max 1 ((avail_h - 1 - max 0 (n_rows - 1)) / n_rows) in
    let grid_h = max 1 (avail_per_row - 2) in
    let n_bins = List.length (bin_hours ~max_rows:grid_h (overview_hours f)) in
    min avail_h (overview_grid_height n_rows n_bins)

let overview (f : Frame.t) w h =
  if w < 10 || h < 3 then Canvas.fit w h I.empty
  else
    let legend = Canvas.line_bg Theme.surface w (Paint.slot_legend ()) in
    let terms = Profile.future f.p in
    let per_row = max 1 ((w - 3) / tile_w) in
    let groups = chunk per_row terms in
    let n_rows = max 1 (List.length groups) in
    let avail_per_row = max 1 ((h - 1 - max 0 (n_rows - 1)) / n_rows) in
    let grid_h = max 1 (avail_per_row - 2) in
    let hour_bins = bin_hours ~max_rows:grid_h (overview_hours f) in
    let axis =
      I.vcat
        (I.void 3 2
        :: List.map
             (fun hrs ->
               I.(
                 hsnap ~align:`Right 2 (Canvas.text Theme.dim (string_of_int (List.hd hrs)))
                 <|> void 1 1))
             hour_bins)
    in
    let render_row ts = I.(axis <|> hcat (List.map (compact_tile f hour_bins) ts)) in
    let body = Canvas.vjoin ~sep:(I.void 0 1) (List.map render_row groups) in
    Canvas.fit w h I.(legend <-> body)
