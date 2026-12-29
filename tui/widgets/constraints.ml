open Notty
open Course

(* ══ unified editable constraints list (`constraints` widget) + course pin inspector (`inspector` widget)
   Every row in `constraints` is one uniform Plan_constraint.eval: editable (e/Enter),
   toggleable (Space), hard/soft (t), deletable (d), and filterable (f) with zero special cases. ══ *)

let detail_image ~back ~hits_sel ~kind (f : Frame.t) (ev : Plan_constraint.eval) =
  let _, stat_attr = Paint.eval_status_badge f ~flash:false ev in
  match (ev.status, ev.violators) with
  | Disabled, _ -> Canvas.text ~back Theme.dim "off"
  | Satisfied, _ -> Canvas.text ~back Theme.dim ev.detail
  | (Advisory | Violated), [] -> Canvas.text ~back stat_attr ev.detail
  | (Advisory | Violated), cs ->
      (* Hoist the remembered selected course to the front when it collides with [ev]
         so the user always sees which course triggered this flashing constraint! *)
      let ordered =
        match f.selected with
        | Some x when hits_sel ->
            let sc = code x in
            sc :: List.filter (fun c -> not (Code.equal c sc)) cs
        | _ -> cs
      in
      let paint_violator c =
        if hits_sel && Frame.is_selected f c then
          Canvas.text (Theme.alert_flash_code ~kind f.m.flash_on) (Paint.course_label f c)
        else Paint.code ~back f c
      in
      let shown = ordered |> List.filteri (fun i _ -> i < 3) |> List.map paint_violator in
      let extra =
        if List.length ordered > 3 then
          [ Canvas.text ~back Theme.dim (Printf.sprintf "+%d" (List.length ordered - 3)) ]
        else []
      in
      I.hcat
        [
          Canvas.text ~back stat_attr (ev.detail ^ ": ");
          Canvas.hjoin ~sep:(Canvas.space ~back 1) (shown @ extra);
        ]

let constraint_row_cells ~back ~focused ~at_cursor (f : Frame.t) (ev : Plan_constraint.eval)
    =
  let row_bg = Paint.row_bg ~back ~focused ~selected:at_cursor in
  let ptr, ptr_attr = Paint.pointer ~focused ~selected:at_cursor in
  let kind = if Plan_constraint.is_clash_rule ev.rule then Frame.Clash else Frame.Rule in
  let hits_sel = Frame.constraint_hits_selected f ev in
  let flash = hits_sel || (at_cursor && focused) in
  let glyph, glyph_attr = Paint.eval_status_badge f ~flash ev in
  let kind_str = if ev.rule.hard then "hard" else "soft" in
  let kind_attr = if ev.rule.hard then Theme.accent else Theme.dim in
  let expr =
    match ev.rule.label with
    | Some lbl ->
        let attr =
          if not ev.rule.enabled then Theme.dim
          else if ev.status = Violated then Theme.bad
          else if ev.status = Advisory then Theme.warn
          else Theme.plain
        in
        Canvas.text ~back:row_bg attr lbl
    | None ->
        if ev.rule.enabled then Paint.filter_expr ~back:row_bg ev.rule.source
        else Canvas.text ~back:row_bg Theme.dim ev.rule.source
  in
  [
    Canvas.Table.text ~back:row_bg ~attr:ptr_attr ptr;
    Canvas.Table.text ~back:row_bg ~attr:glyph_attr glyph;
    Canvas.Table.text ~back:row_bg ~attr:kind_attr kind_str;
    Canvas.Table.cell expr;
    Canvas.Table.cell (detail_image ~back:row_bg ~hits_sel ~kind f ev);
  ]

(* ── 1. Unified editable Constraints list widget ── *)
let natural_height (f : Frame.t) = 1 + max 1 (List.length f.constraints)

let widget (f : Frame.t) w h =
  let focused = f.m.focus = "constraints" in
  let bg = Theme.surface in
  let cur = f.m.rule_cursor in
  let toolbar =
    if focused then
      Canvas.hjoin ~sep:(Canvas.space 2)
        [
          Paint.key_hint "↑↓" "move";
          Paint.key_hint "n" "new";
          Paint.key_hint "e/Enter" "edit";
          Paint.key_hint "Space" "on/off";
          Paint.key_hint "t" "hard/soft";
          Paint.key_hint "d" "del";
          Paint.key_hint "f" "filter";
          Paint.key_hint "Esc" "back";
        ]
    else
      match (f.selected, Frame.selected_constraint_hits f) with
      | Some x, (_ :: _ as hits) ->
          let n = List.length hits in
          I.hcat
            [
              Paint.code f (code x);
              Canvas.text Theme.warn
                (Printf.sprintf " collides with %d constraint%s" n (if n = 1 then "" else "s"));
              Canvas.text Theme.dim " · press ";
              Canvas.text Theme.strong "c";
              Canvas.text Theme.dim " to inspect/edit";
            ]
      | _ ->
          I.hcat
            [
              Canvas.text Theme.dim "Press ";
              Canvas.text Theme.strong "c";
              Canvas.text Theme.dim " to focus & edit any constraint (";
              Canvas.text Theme.strong "n";
              Canvas.text Theme.dim " new, ";
              Canvas.text Theme.strong "e";
              Canvas.text Theme.dim " edit, ";
              Canvas.text Theme.strong "Space";
              Canvas.text Theme.dim " toggle)";
            ]
  in
  let rendered_rows =
    match f.constraints with
    | [] ->
        [
          I.hcat
            [
              Canvas.text Theme.dim "  No constraints — press ";
              Canvas.text Theme.strong "n";
              Canvas.text Theme.dim " to add e.g. ";
              Paint.filter_expr "exercises or start >= 10";
              Canvas.text Theme.dim ", ";
              Paint.filter_expr "not fri";
            ];
        ]
    | evals ->
        let rows =
          List.mapi
            (fun i ev ->
              constraint_row_cells ~back:bg ~focused ~at_cursor:(i = cur) f ev)
            evals
        in
        let ws = Canvas.Table.widths rows in
        List.mapi
          (fun i row ->
            let row_bg = Paint.row_bg ~back:bg ~focused ~selected:(i = cur) in
            Canvas.line_bg row_bg w (Canvas.Table.row ~back:row_bg ~gap:1 ws row))
          rows
  in
  let avail = max 1 (h - 1) in
  let visible =
    if focused then Cursor.window ~height:avail ~cursor:cur rendered_rows
    else Cursor.window ~height:avail ~cursor:0 rendered_rows
  in
  Canvas.fit w h (I.vcat (toolbar :: visible))

(* ── 2. Course Constraint & Pin Simulation Inspector (`inspector` widget) ── *)
let status_and_load (f : Frame.t) (x : Course.t) t =
  let current = slot x = Some t in
  match restriction f.p x t with
  | Some r ->
      ( Canvas.Table.text ~attr:Theme.dim "blocked",
        Canvas.Table.text ~attr:Theme.dim (restriction_text f.p x r),
        Canvas.Table.cell I.empty )
  | None ->
      let r = Placement.inspect f.w f.st f.cs f.projection x t in
      let delta = r.demand - r.before in
      let has_blockers = r.missing <> [] || r.conflict <> None in
      let status_cell =
        if current then Canvas.Table.text ~attr:Theme.strong "current"
        else if has_blockers then Canvas.Table.text ~attr:Theme.bad "invalid"
        else if Profile.over_cap f.p r.after then Canvas.Table.text ~attr:Theme.bad "over cap"
        else if r.fit = Placement.Fit_bad then Canvas.Table.text ~attr:Theme.bad "violates"
        else if r.moves <> [] then Canvas.Table.text ~attr:Theme.warn "shifts"
        else if r.fit = Placement.Fit_warn then Canvas.Table.text ~attr:Theme.warn "warns"
        else Canvas.Table.text ~attr:Theme.good "fits"
      in
      let load_img =
        if current then
          match f.p.max_load with
          | None ->
              I.(Paint.cap_load f.p r.before <|> Canvas.text Theme.dim " (uncapped)")
          | Some cap ->
              let free = cap - r.before in
              let note =
                if free >= 0 then Printf.sprintf " (%d free)" free
                else Printf.sprintf " (%d over)" (-free)
              in
              I.(
                Paint.cap_load f.p r.before
                <|> Canvas.text (if free >= 0 then Theme.dim else Theme.bad) note)
        else if r.after = r.demand then
          let plus = if delta > 0 then Printf.sprintf " (+%d)" delta else " (+0)" in
          let over =
            match f.p.max_load with
            | Some cap when r.after > cap ->
                Canvas.text Theme.bad (Printf.sprintf " %d over" (r.after - cap))
            | _ -> I.empty
          in
          I.(Paint.cap_load f.p r.after <|> Canvas.text Theme.dim plus <|> over)
        else
          I.(
            Paint.cap_load f.p r.after
            <|> Canvas.text Theme.dim (Printf.sprintf " (was %d→%d)" r.demand r.after))
      in
      let missing_img (e : Prereq.edge) =
        I.hcat
          [
            Canvas.text Theme.bad "needs ";
            Canvas.hjoin ~sep:(Canvas.text Theme.dim " ∨ ") (List.map (Paint.code f) e.before);
          ]
      in
      let ripple_parts =
        (if r.uncertain then [ Canvas.text Theme.warn "uncertain offer" ] else [])
        @ List.map missing_img r.missing
        @ (match r.conflict with
          | None -> []
          | Some c -> [ I.(Canvas.text Theme.bad "conflicts " <|> Paint.code f c) ])
        @
        match r.moves with
        | [] -> []
        | ms ->
            [
              I.(
                Canvas.text Theme.dim "moves "
                <|> Canvas.hjoin ~sep:(Canvas.space 2) (List.map (Paint.move f) ms));
            ]
      in
      ( status_cell,
        Canvas.Table.cell load_img,
        Canvas.Table.cell (Canvas.hjoin ~sep:(Canvas.space 2) ripple_parts) )

let pin_table (f : Frame.t) (x : Course.t) =
  match x.choice with
  | Took _ ->
      [ Canvas.text Theme.dim "  History is fixed — taken courses cannot be rescheduled." ]
  | _ ->
      let headers =
        [
          Canvas.Table.text " ";
          Canvas.Table.text ~attr:Theme.dim "Semester";
          Canvas.Table.text ~attr:Theme.dim "Outcome";
          Canvas.Table.text ~attr:Theme.dim "Resulting load";
          Canvas.Table.text ~attr:Theme.dim "Solver ripple / notes";
        ]
      in
      let row_of t =
        let current = slot x = Some t in
        let marker =
          Canvas.Table.text
            ~attr:(if current then Theme.strong else Theme.dim)
            (if current then "●" else " ")
        in
        let sem_c =
          Canvas.Table.cell
            (Paint.sem ~form:`Full ~attr:(if current then Theme.strong else Theme.dim) f.p t)
        in
        let st_c, load_c, ripple_c = status_and_load f x t in
        [ marker; sem_c; st_c; load_c; ripple_c ]
      in
      let rows = headers :: List.map row_of (Profile.future f.p) in
      let ws = Canvas.Table.widths rows in
      List.map (Canvas.Table.row ws) rows

let inspector (f : Frame.t) w h =
  match f.selected with
  | None -> Canvas.fit w h (Canvas.text Theme.dim "No course selected")
  | Some x ->
      let header =
        I.hcat
          [
            Paint.code ~force_code:true f (code x);
            Canvas.space 2;
            Canvas.text Theme.bold x.info.name;
            Canvas.text Theme.dim
              (Printf.sprintf "  ·  %d ECTS  ·  %s" (ects x) (Category.name x.counts.id));
          ]
      in
      let course_items =
        Constraint_query.for_course ~grades:f.grades ~equivs:f.equivs f.p f.w.prereqs
          f.w.assumed f.idx f.cs f.constraints x
      in
      let c_rows = List.map Paint.course_constraint_cells course_items in
      let c_ws = Canvas.Table.widths c_rows in
      let c_lines = List.map (fun r -> I.(Canvas.space 2 <|> Canvas.Table.row c_ws r)) c_rows in
      let rows =
        [ header; I.void 0 1; Canvas.text Theme.accent_bold ("Constraints for " ^ Paint.code_name (code x)) ]
        @ c_lines
        @ [ I.void 0 1; Canvas.text Theme.accent_bold "If pinned to another semester" ]
        @ pin_table f x
      in
      Canvas.fit w h (I.vcat rows)
