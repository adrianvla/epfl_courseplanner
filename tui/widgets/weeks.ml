open Notty
open Course

(* ══ unified weekly calendars: detailed full-screen (weeks) + compressed overview (calendar)
   Both projections route every cell through Frame.classify_cell -> Paint.Make_calendar_cell
   (Detailed_cell / Compact_cell) so lecture (blue), exercises (green), lab (magenta),
   clashes, rule alerts, previews, and striped selected blocks behave identically everywhere. ══ *)

(* ── shared semester header helper ── *)
let sem_header ?(compact = false) (f : Frame.t) t =
  let total = Plan.sem_ects ~grades:f.grades f.cs t in
  let n_clashes = List.length (Frame.sem_clash_spans f t) in
  let sem_hit = Frame.is_focused_semester f t in
  let alert_kind = Option.value ~default:Frame.Rule (Frame.focused_alert_kind f) in
  let sem_flash = Theme.alert_flash_code ~kind:alert_kind f.m.flash_on in
  let tag_attr =
    if sem_hit then sem_flash
    else if Profile.is_future f.p t then Theme.bold
    else Theme.dim
  in
  if compact then
    let tag = Paint.sem ~form:`Short ~attr:tag_attr f.p t in
    let ects =
      if sem_hit then Canvas.text sem_flash (string_of_int total)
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
  let ctx : Paint.detailed_ctx = { width = box_w; continues = Week.continues here d hr } in
  I.(Paint.Detailed_cell.draw f ~term:t ~here ~ctx d [ hr ] <|> void (col_w - box_w) 1)

let day_end = 19

let mini_week (f : Frame.t) t w h =
  let here = Week.of_semester f.cs t in
  let hours = Week.hours ~until:day_end here in
  let col_w = max 3 ((w - 3) / 5) in
  let title = sem_header ~compact:false f t in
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
  let spans = Frame.sem_clash_spans f t in
  let untimed = Week.untimed here in
  let foot =
    (if spans = [] then [ Canvas.text Theme.good "no clashes" ]
     else List.map (Paint.clash_span f) spans)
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

let compact_cell (f : Frame.t) t here d hrs =
  Paint.Compact_cell.draw f ~term:t ~here ~ctx:() d hrs

(* 5 days × 2 cols = 10 cols + 1 col gap between semesters (fits 8 semesters BA3..MA4 in 1 row) *)
let tile_w = 11

let compact_tile (f : Frame.t) hour_bins t =
  let here = Week.of_semester f.cs t in
  let header = I.hsnap ~align:`Left tile_w (sem_header ~compact:true f t) in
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

let chunk_balanced per_row xs =
  let n = List.length xs in
  if n = 0 || per_row <= 0 then []
  else
    let n_rows = max 1 ((n + per_row - 1) / per_row) in
    let k = max 1 ((n + n_rows - 1) / n_rows) in
    chunk k xs

let overview_hours (f : Frame.t) =
  let courses = List.concat_map (Week.of_semester f.cs) (Profile.span f.p) in
  Week.hours ~until:day_end courses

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
  let terms = Profile.span f.p in
  let per_row = max 1 ((w - 3) / tile_w) in
  let n_rows = max 1 (List.length (chunk_balanced per_row terms)) in
  overview_grid_height n_rows (List.length (overview_hours f))

let overview_rendered_height (f : Frame.t) w avail_h =
  if w < 10 || avail_h < 3 then avail_h
  else
    let terms = Profile.span f.p in
    let per_row = max 1 ((w - 3) / tile_w) in
    let n_rows = max 1 (List.length (chunk_balanced per_row terms)) in
    let avail_per_row = max 1 ((avail_h - 1 - max 0 (n_rows - 1)) / n_rows) in
    let grid_h = max 1 (avail_per_row - 2) in
    let n_bins = List.length (bin_hours ~max_rows:grid_h (overview_hours f)) in
    min avail_h (overview_grid_height n_rows n_bins)

let overview (f : Frame.t) w h =
  if w < 10 || h < 3 then Canvas.fit w h I.empty
  else
    let legend = Canvas.line_bg Theme.surface w (Paint.slot_legend ()) in
    let terms = Profile.span f.p in
    let per_row = max 1 ((w - 3) / tile_w) in
    let groups = chunk_balanced per_row terms in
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

(* ── 3. One semester, full size (`week` layout): every course in every hour on its own
   line, so clashes read without the marquee. The semester shown is the pinned one
   (←→ in this pane), else the selected course's, else the first one ahead. ── *)
let shown_sem (f : Frame.t) =
  match f.m.week_sem with
  | Some t -> t
  | None -> (
      match Option.bind f.selected Course.slot with
      | Some t -> t
      | None -> (
          match Profile.future f.p with
          | t :: _ -> t
          | [] -> f.p.now))

let kind_word = function Slot.Lecture -> "lecture" | Exercises -> "exercises" | Lab -> "lab"

(* the legend a printed timetable needs: the three kinds of meeting, nothing else *)
let kind_legend () =
  Canvas.hjoin ~sep:(Canvas.space 2)
    (List.map
       (fun k -> I.(Canvas.text (Theme.of_slot_box k) "  " <|> Canvas.text Theme.dim (" " ^ kind_word k)))
       [ Slot.Lecture; Exercises; Lab ])

let week (f : Frame.t) w h =
  let t = shown_sem f in
  let clean = f.m.week_clean in
  (* clean: the semester as it will be lived and printed: only what counts, no marks *)
  let here = Week.of_semester f.cs t |> List.filter (fun x -> (not clean) || Course.counted x) in
  let name c =
    match List.find_opt (fun x -> Code.equal (code x) c) here with
    | Some x -> x.info.name
    | None -> ""
  in
  let hours = Week.hours ~until:day_end here in
  let label_w = 3 in
  let col_w = max 6 ((w - label_w) / 5 - 1) in
  (* entries of a cell in a stable order: earlier start first, then code *)
  let cell d hr =
    Week.cell here d hr
    |> List.sort (fun (a : Week.entry) b ->
        compare (a.slot.start, Code.to_string a.code) (b.slot.start, Code.to_string b.code))
  in
  let title =
    I.hcat
      ((if clean then
          [
            Canvas.text Theme.bold (Timetable.title f.p t);
            Canvas.text Theme.dim (Printf.sprintf "  %d ECTS" (Plan.sem_ects ~grades:f.grades f.cs t));
          ]
        else [ sem_header f t ])
      @ match f.m.notice with Some n -> [ Canvas.text Theme.good ("   " ^ n) ] | None -> [])
  in
  let spans = Frame.sem_clash_spans f t in
  let untimed = Week.untimed here in
  let foot =
    (if clean then []
     else if spans = [] then [ Canvas.text Theme.good "no clashes" ]
     else List.map (Paint.clash_span f) spans)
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
  (* every hour gets the same height, all the screen gives it; a cell with more courses
     than lines says "+n".
     Hour boundaries are drawn by underlining each hour's last line, so they cost no
     lines and never compete with the rows for height. *)
  let fixed = 3 + 1 + List.length foot + 1 in
  let n = max 1 (List.length hours) in
  let row_h = max 1 (max 0 (h - fixed) / n) in
  let pad s = Canvas.truncate col_w s |> fun s -> s ^ String.make (max 0 (col_w - Canvas.text_width s)) ' ' in
  let attr_of (e : Week.entry) =
    if clean then Theme.of_slot_box e.kind else Paint.slot_box_attr f ~conflict:`None e
  in
  (* a line of a cell as data (mark, body), so the boundary can be drawn on it later *)
  let blank = ((Theme.dim, " "), (Theme.dim, pad "")) in
  (* a cell: exactly [row_h] lines. Its entries share them; each entry's first line
     names it, the rest are filled in its colour, so a course is a solid block *)
  let cell_lines d hr =
    let es = cell d hr in
    let clash = (not clean) && Week.clash es in
    let shown, hidden =
      if List.length es <= row_h then (es, 0)
      else (List.filteri (fun i _ -> i < row_h - 1) es, List.length es - (row_h - 1))
    in
    let k = max 1 (List.length shown) in
    let budget = if hidden > 0 then row_h - 1 else row_h in
    let lines_for i = (budget / k) + if i < budget mod k then 1 else 0 in
    let block i (e : Week.entry) =
      let a = attr_of e in
      let text = Printf.sprintf "%s %s · %s" (Code.to_string e.code) (kind_word e.kind) (name e.code) in
      let mark = if clash then (Theme.clash, "×") else (a, " ") in
      List.init (lines_for i) (fun j -> (mark, (a, pad (if j = 0 then text else ""))))
    in
    let more =
      if hidden = 0 then []
      else
        let more = pad (Printf.sprintf "+%d more here" hidden) in
        [ (if clean then ((Theme.dim, " "), (Theme.dim, more)) else ((Theme.clash, "×"), (Theme.clash, more))) ]
    in
    let lines =
      if row_h = 1 && List.length es > 1 then
        (* one line for several courses: their codes, so the clash is still named *)
        [
          ( (Theme.dim, if clean then " " else "×"),
            ((if clean then Theme.plain else Theme.clash), pad (String.concat " × " (List.map (fun (e : Week.entry) -> Code.to_string e.code) es))) );
        ]
      else List.concat (List.mapi block shown) @ more
    in
    List.filteri (fun i _ -> i < row_h) lines @ List.init (max 0 (row_h - List.length lines)) (fun _ -> blank)
  in
  (* a course running on into the next hour keeps its block whole: no line through it *)
  let continues d hr =
    let now = cell d hr and next = cell d (hr + 1) in
    now <> []
    && List.length now = List.length next
    && List.for_all (fun (e : Week.entry) -> e.slot.stop > hr + 1) now
  in
  let draw ~ruled ((ma, ms), (ba, bs)) =
    let r a = if ruled then Theme.ruled a else a in
    I.(Canvas.text (r ma) ms <|> Canvas.text (r ba) bs)
  in
  let row ~last hr =
    let ruled_at i = (not last) && i = row_h - 1 in
    let label =
      I.vcat
        (List.init row_h (fun i ->
             let s = if i = 0 then Printf.sprintf "%*d" (label_w - 1) hr else String.make (label_w - 1) ' ' in
             Canvas.text (if ruled_at i then Theme.ruled Theme.dim else Theme.dim) s))
    in
    let column d =
      let through = continues d hr in
      let bar = List.init row_h (fun i -> Canvas.text (if ruled_at i then Theme.ruled Theme.dim else Theme.dim) "│") in
      let body = List.mapi (fun i l -> draw ~ruled:(ruled_at i && not through) l) (cell_lines d hr) in
      [ I.vcat bar; I.vcat body ]
    in
    I.hcat (label :: List.concat_map column Slot.days)
  in
  let days =
    I.hcat
      (I.void (label_w - 1) 1
      :: List.map
           (fun d -> I.hsnap ~align:`Left (col_w + 2) (Canvas.text Theme.dim ("  " ^ Slot.day_name d)))
           Slot.days)
  in
  let grid = List.mapi (fun i hr -> row ~last:(i = List.length hours - 1) hr) hours in
  Canvas.fit w h
    (I.vcat
       ((title :: (if clean then kind_legend () else Paint.slot_legend ()) :: days :: grid)
       @ (I.void 0 1 :: foot)))
