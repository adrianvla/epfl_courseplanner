open Notty
open Course

(* ══ catalogue: block / season / semester grouped table + visual priority + semester chooser ══ *)
let strip_w = 4

let is_master_boundary (p : Profile.t) i t =
  i > 0 && Sem.compare t (Profile.effective_master_start p) = 0

let strip_labels (f : Frame.t) =
  let selected_sem = Option.bind f.selected slot in
  let terms = Profile.span f.p in
  let divider = Canvas.text Theme.dim "│" in
  let one i t =
    let is_sel_sem = selected_sem = Some t in
    let attr = if is_sel_sem then Theme.accent_bold else Theme.dim in
    let cell =
      Canvas.line_bg Theme.surface strip_w
        (Canvas.text attr (" " ^ Profile.short_tag f.p t))
    in
    if is_master_boundary f.p i t then I.(divider <|> cell) else cell
  in
  I.(divider <|> hcat (List.mapi one terms))

let strip ?(back = Theme.surface) (f : Frame.t) (x : Course.t) =
  let terms = Profile.span f.p in
  let divider = Canvas.text ~back Theme.dim "│" in
  let alert_kind = Option.value ~default:Frame.Rule (Frame.focused_alert_kind f) in
  let is_sel = Frame.is_selected f (code x) in
  let mark i t =
    let here = slot x = Some t in
    let fit = if is_sel then Frame.selected_fit_at f t else None in
    let broken =
      here && ((Frame.health_of f (code x)).level = Broken || fit = Some Placement.Fit_bad)
    in
    let rule_hit = here && Frame.is_focused_violator f (code x) in
    let s, attr =
      match x.choice with
      | Took _ when here -> (
          match Grade.outcome f.grades f.cs x with
          | Grade.Passed -> ("✓", Theme.good)
          | Grade.Compensated -> ("~", Theme.warn)
          | Grade.Failed -> ("✗", Theme.bad)
          | Grade.Ungraded -> ("✓", Theme.dim))
      | Took _ -> (" ", Theme.plain)
      | Want { pin = Some _; _ } when here ->
          ( "◆",
            if rule_hit then Theme.alert_flash_code ~kind:alert_kind f.m.flash_on
            else if broken then Theme.bad
            else if fit = Some Placement.Fit_warn then Theme.warn
            else Theme.accent_bold )
      | Want { sure = true; _ } when here ->
          ( "●",
            if rule_hit then Theme.alert_flash_code ~kind:alert_kind f.m.flash_on
            else if broken then Theme.bad
            else if fit = Some Placement.Fit_warn then Theme.warn
            else Theme.good )
      | Want { sure = false; _ } when here ->
          ( "○",
            if rule_hit then Theme.alert_flash_code ~kind:alert_kind f.m.flash_on
            else if broken then Theme.bad
            else Theme.warn )
      | _ when Profile.is_future f.p t && possible f.p x t ->
          let glyph = if Offer.eval x.info.offer t = Offer.Unsure then "?" else "·" in
          let attr =
            match fit with
            | Some sf -> Theme.of_slot_fit sf
            | None ->
                if Offer.eval x.info.offer t = Offer.Unsure then Theme.warn else Theme.dim
          in
          (glyph, attr)
      | _ -> (" ", Theme.plain)
    in
    let cell = Canvas.line_bg back strip_w (Canvas.text ~back attr (" " ^ s)) in
    if is_master_boundary f.p i t then I.(divider <|> cell) else cell
  in
  I.(divider <|> hcat (List.mapi mark terms))

let season_name : App.season_group -> string = function
  | Autumn_only -> "Autumn"
  | Spring_only -> "Spring"
  | Either -> "Autumn or spring"
  | History -> "Taken"

type line = Header of App.section_key * Course.t list | Course of Course.t | Blank

let layout (f : Frame.t) =
  f.grouped
  |> List.concat_map (fun (k, xs) ->
      (Header (k, xs) :: List.map (fun x -> Course x) xs) @ [ Blank ])

let cursor_line (m : App.model) lines =
  let rec find i = function
    | [] -> 0
    | Course x :: _ when Some (code x) = m.cursor -> i
    | _ :: rest -> find (i + 1) rest
  in
  find 0 lines

let scroll h (f : Frame.t) =
  let m = f.m in
  let lines = layout f in
  let top =
    Cursor.scroll_to ~margin:2 ~height:h ~len:(List.length lines)
      ~cur:(cursor_line m lines) m.top
  in
  { m with top }

let status_badge ?(back = Theme.surface) (f : Frame.t) (x : Course.t) =
  let tag =
    match Paint.grade_badge ~back f x with
    | Some gb -> I.hsnap ~align:`Left 4 gb
    | None -> (
        match x.choice with
        | Want { sure = true; _ } -> Canvas.text ~back Theme.good "in  "
        | Want { sure = false; _ } -> Canvas.text ~back Theme.warn "may "
        | Out -> Canvas.space ~back 4
        | Took _ -> Canvas.text ~back Theme.dim "tkn ")
  in
  let mark =
    if Frame.is_focused_violator f (code x) then
      let kind = Option.value ~default:Frame.Rule (Frame.focused_alert_kind f) in
      let ch = if kind = Frame.Clash then "×" else "!" in
      Canvas.text (Theme.alert_flash_code ~kind f.m.flash_on) ch
    else Paint.health_mark ~back f x
  in
  I.(tag <|> mark)

let section_header (f : Frame.t) key xs =
  match key with
  | App.Block cat ->
      let title = Category.name cat.id in
      let ects_part =
        match Constraint_query.find_for_category f.constraints cat with
        | Some (ok, detail) ->
            Canvas.text
              (if ok then Theme.good else Theme.warn)
              (Printf.sprintf "  %s%s" detail (if ok then " ✓" else ""))
        | None ->
            let active = List.filter (fun x -> x.choice <> Out) xs in
            Canvas.text Theme.dim
              (Printf.sprintf "  %d chosen · %d ECTS" (List.length active)
                 (Plan.ects active))
      in
      let avg_part =
        match Constraint_query.find_avg_for_category f.constraints cat with
        | Some ck ->
            Canvas.text
              (if ck.ok then Theme.good else Theme.bad)
              ("  avg " ^ ck.detail)
        | None -> (
            match Grade.block_avg f.grades f.cs cat with
            | Some a -> Canvas.text Theme.dim ("  avg " ^ Grade.show_avg a)
            | None -> I.empty)
      in
      I.hcat [ Canvas.text Theme.bold title; ects_part; avg_part ]
  | App.Season gr ->
      let chosen_xs = List.filter chosen xs in
      let summary =
        if gr = App.History then Printf.sprintf "  %d courses" (List.length xs)
        else
          Printf.sprintf "  %d chosen · %d ECTS" (List.length chosen_xs)
            (Plan.ects chosen_xs)
      in
      I.(Canvas.text Theme.bold (season_name gr) <|> Canvas.text Theme.dim summary)
  | App.Term (Some t) ->
      let total = Plan.sem_ects ~grades:f.grades f.cs t in
      I.hcat
        [
          Paint.sem ~form:`Full ~attr:Theme.bold f.p t;
          Canvas.space 2;
          Paint.sem_load ~show_cap:true ~quiet_ok:true f.p t total;
          Canvas.text Theme.dim " ECTS";
        ]
  | App.Term None ->
      I.(
        Canvas.text Theme.bold "Unchosen"
        <|> Canvas.text Theme.dim (Printf.sprintf "  %d candidates" (List.length xs)))

let catalogue (f : Frame.t) w h =
  let terms = Profile.span f.p in
  let has_ma_div =
    match terms with
    | _ :: rest ->
        List.exists
          (fun t -> Sem.compare t (Profile.effective_master_start f.p) = 0)
          rest
    | [] -> false
  in
  let strip_total =
    1 + (strip_w * List.length terms) + if has_ma_div then 1 else 0
  in
  let name_w = max 8 (min 36 (w - strip_total - 28)) in
  let cells ?(back = Theme.surface) x =
    [
      Canvas.Table.cell (status_badge ~back f x);
      Canvas.Table.cell (Paint.level ~back x);
      Canvas.Table.cell (Paint.code ~back ~force_code:true f (code x));
      Canvas.Table.cell (Paint.course_name ~back ~width:name_w f x);
      Canvas.Table.text ~back ~attr:Theme.dim ~right:true (string_of_int (ects x));
      Canvas.Table.cell (Paint.rating ~back f x);
    ]
  in
  let col_headers =
    [
      Canvas.Table.text ~attr:Theme.dim "St";
      Canvas.Table.text ~attr:Theme.dim "Lv";
      Canvas.Table.text ~attr:Theme.dim "Code";
      Canvas.Table.text ~attr:Theme.dim
        (Printf.sprintf "Course [by %s]" (App.grouping_name f.m.grouping));
      Canvas.Table.text ~attr:Theme.dim ~right:true "Cr";
      Canvas.Table.text ~attr:Theme.dim "Rate";
    ]
  in
  let ws =
    let base = Canvas.Table.widths (col_headers :: List.map cells f.cs) in
    List.mapi (fun i cw -> if i = 5 then max 3 cw else cw) base
  in
  let row_w = Canvas.Table.total_width ~gap:1 ws + 1 in
  let cat_focused = f.m.focus = "catalogue" in
  let render_line = function
    | Header (k, xs) -> section_header f k xs
    | Course x ->
        let back =
          Paint.row_bg ~back:Theme.surface ~focused:cat_focused
            ~selected:(Frame.is_selected f (code x))
        in
        let left = Canvas.line_bg back row_w (Canvas.Table.row ~back ~gap:1 ws (cells ~back x)) in
        Canvas.line_bg back w I.(left <|> strip ~back f x)
    | Blank -> I.void 0 1
  in
  let query = App.active f.m in
  let filter_line =
    if f.visible = [] then
      [ I.(Canvas.text Theme.warn "No matches  / " <|> Paint.filter_expr query.source) ]
    else if query.source = "" then []
    else
      let bulk = Canvas.text Theme.dim "   I:all-in  M:all-maybe  X:clear" in
      [
        I.(
          Canvas.text Theme.strong (Printf.sprintf "%d  / " (List.length f.visible))
          <|> Paint.filter_expr query.source
          <|> bulk);
      ]
  in
  let col_header_line =
    I.(
      Canvas.line_bg Theme.surface row_w (Canvas.Table.row ~gap:1 ws col_headers)
      <|> strip_labels f)
  in
  let top_lines = filter_line @ [ col_header_line ] in
  let body_h = max 0 (h - List.length top_lines) in
  let lines = layout f in
  Canvas.fit w h
    (I.vcat
       (top_lines
       @ (lines
         |> List.filteri (fun i _ -> i >= f.m.top && i < f.m.top + body_h)
         |> List.map render_line)))
