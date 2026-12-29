open Notty
open Course

(* ══ unified weekly calendars: detailed full-screen (weeks) + compressed overview (calendar)
   Both projections route every slot through Paint.slot_attr and Paint.slot_legend so
   lecture (blue), exercises (green), lab (magenta), clash (red), and selection highlights
   behave identically everywhere. ══ *)

(* ── shared semester header helper ── *)
let sem_header ?(compact = false) (f : Frame.t) t here =
  let total = Plan.sem_ects f.cs t in
  let n_clashes = List.length (Week.clash_spans here) in
  if compact then
    let tag = Paint.sem ~form:`Short ~attr:Theme.bold f.p t in
    let ects = Paint.load ~show_cap:false ~quiet_ok:true f.p total in
    let clash_badge =
      if n_clashes = 0 then I.empty
      else Canvas.text Theme.bad (Printf.sprintf " !%d" n_clashes)
    in
    I.(tag <|> Canvas.space 1 <|> ects <|> clash_badge)
  else
    I.hcat
      [
        Paint.sem ~form:`Full ~attr:Theme.bold f.p t;
        Canvas.space 2;
        Paint.load ~show_cap:false ~quiet_ok:true f.p total;
        Canvas.text Theme.dim " ECTS";
      ]

(* ── 1. Detailed semester view (used by `weeks` layout) ── *)
let detailed_cell (f : Frame.t) here col_w d hr =
  let es = Week.cell here d hr in
  if Week.clash es then
    let more = Printf.sprintf "+%d" (List.length es - 1) in
    let s =
      Canvas.truncate (col_w - 1 - String.length more) (Paint.code_name (List.hd es).code)
      ^ more
    in
    I.hsnap ~align:`Left col_w (Canvas.text Theme.clash s)
  else
    match es with
    | [] -> I.void col_w 1
    | e :: _ ->
        let s = if Week.continues here d hr e then "│" else Paint.code_name e.code in
        let attr = Paint.slot_attr f e in
        I.hsnap ~align:`Left col_w (Canvas.text attr (Canvas.truncate (col_w - 1) s))

let mini_week (f : Frame.t) t w h =
  let here = Week.of_semester f.cs t in
  let hours = Week.hours ~until:18 here in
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
          :: List.map (fun d -> detailed_cell f here col_w d hr) Slot.days))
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

(* ── 2. Compressed calendar overview (for the normal `planner` panel) ── *)
let day_initial = function
  | Slot.Mon -> "M"
  | Slot.Tue -> "T"
  | Slot.Wed -> "W"
  | Slot.Thu -> "T"
  | Slot.Fri -> "F"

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
  if has_clash then Canvas.text Theme.clash "× "
  else
    match (es, preview) with
    | _ :: _, Some _ when List.exists (fun (x : Week.entry) -> x.counted) es ->
        (* candidate course would clash with an existing counted slot here *)
        Canvas.text Theme.clash "◇ "
    | [], Some s ->
        Canvas.text (Theme.of_slot_kind s.kind) "◇ "
    | [], None -> Canvas.text Theme.dim "· "
    | _ ->
        (* prioritize selected course entry if multiple non-clashing entries in a 2h bin *)
        let chosen_e =
          match List.find_opt (fun (e : Week.entry) -> Frame.is_selected f e.code) es with
          | Some e -> e
          | None -> (
              match List.find_opt (fun (e : Week.entry) -> e.counted) es with
              | Some e -> e
              | None -> List.hd es)
        in
        let attr = Paint.slot_attr f chosen_e in
        let glyph =
          if Frame.is_selected f chosen_e.code then "◆ "
          else if chosen_e.counted then "█ "
          else "░ "
        in
        Canvas.text attr glyph

let tile_w = 11

let compact_tile (f : Frame.t) hour_bins t =
  let here = Week.of_semester f.cs t in
  let header = I.hsnap ~align:`Left tile_w (sem_header ~compact:true f t here) in
  let days =
    I.hsnap ~align:`Left tile_w
      (I.hcat (List.map (fun d -> Canvas.text Theme.dim (day_initial d ^ " ")) Slot.days))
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

let overview (f : Frame.t) w h =
  if w < 10 || h < 3 then Canvas.fit w h I.empty
  else
    let legend =
      let sel_hint =
        I.(
          Canvas.text Theme.strong "◆"
          <|> Canvas.text Theme.dim " selected  "
          <|> Canvas.text Theme.accent "◇"
          <|> Canvas.text Theme.dim " preview")
      in
      Canvas.split_lr w (Paint.slot_legend ()) sel_hint
    in
    let terms = Profile.future f.p in
    let per_row = max 1 ((w - 3) / tile_w) in
    let groups = chunk per_row terms in
    let n_rows = max 1 (List.length groups) in
    let avail_per_row = max 1 ((h - 1 - max 0 (n_rows - 1)) / n_rows) in
    let grid_h = max 1 (avail_per_row - 2) in
    let hour_bins =
      if grid_h >= 10 then List.init 10 (fun i -> [ 8 + i ])
      else [ [ 8; 9 ]; [ 10; 11 ]; [ 12; 13 ]; [ 14; 15 ]; [ 16; 17 ] ]
    in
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
    let render_row ts =
      I.(axis <|> hcat (List.map (compact_tile f hour_bins) ts))
    in
    let body = Canvas.vjoin ~sep:(I.void 0 1) (List.map render_row groups) in
    Canvas.fit w h I.(legend <-> body)
