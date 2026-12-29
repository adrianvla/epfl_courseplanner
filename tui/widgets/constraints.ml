open Notty
open Course

(* ══ solver & constraints overlay:
   1. Formal constraints (formulas to satisfy) for the selected course
   2. Plain-English pin simulation for every future semester
   3. Global solver invariants across the whole plan ══ *)
let bg = Theme.popup_bg

let status_and_load (f : Frame.t) (x : Course.t) t =
  let current = slot x = Some t in
  match restriction f.p x t with
  | Some r ->
      ( Canvas.Table.text ~back:bg ~attr:Theme.dim "blocked",
        Canvas.Table.text ~back:bg ~attr:Theme.dim (restriction_text f.p x r),
        Canvas.Table.cell I.empty )
  | None ->
      let r = Placement.inspect f.w f.st f.cs f.projection x t in
      let delta = r.demand - r.before in
      let has_blockers = r.missing <> [] || r.conflict <> None in
      let status_cell =
        if current then Canvas.Table.text ~back:bg ~attr:Theme.strong "current"
        else if has_blockers then Canvas.Table.text ~back:bg ~attr:Theme.bad "invalid"
        else if r.after > f.p.max_load then
          Canvas.Table.text ~back:bg ~attr:Theme.bad "over cap"
        else if r.moves <> [] then
          Canvas.Table.text ~back:bg ~attr:Theme.warn "shifts"
        else Canvas.Table.text ~back:bg ~attr:Theme.good "fits"
      in
      let load_img =
        if current then
          let free = f.p.max_load - r.before in
          let note =
            if free >= 0 then Printf.sprintf " (%d free)" free
            else Printf.sprintf " (%d over)" (-free)
          in
          I.(
            Paint.load ~back:bg f.p r.before
            <|> Canvas.text ~back:bg (if free >= 0 then Theme.dim else Theme.bad) note)
        else if r.after = r.demand then
          let plus =
            if delta > 0 then Printf.sprintf " (+%d)" delta else " (+0)"
          in
          let over =
            if r.after > f.p.max_load then
              Canvas.text ~back:bg Theme.bad
                (Printf.sprintf " %d over" (r.after - f.p.max_load))
            else I.empty
          in
          I.(Paint.load ~back:bg f.p r.after <|> Canvas.text ~back:bg Theme.dim plus <|> over)
        else
          (* overflowed initially, solver shifted another course *)
          I.(
            Paint.load ~back:bg f.p r.after
            <|> Canvas.text ~back:bg Theme.dim (Printf.sprintf " (was %d→%d)" r.demand r.after))
      in
      let missing_img (e : Prereq.edge) =
        I.hcat
          [
            Canvas.text ~back:bg Theme.bad "needs ";
            Canvas.hjoin ~sep:(Canvas.text ~back:bg Theme.dim " ∨ ")
              (List.map (Paint.code ~back:bg f) e.before);
          ]
      in
      let ripple_parts =
        (if r.uncertain then [ Canvas.text ~back:bg Theme.warn "uncertain offer" ] else [])
        @ List.map missing_img r.missing
        @ (match r.conflict with
          | None -> []
          | Some c ->
              [ I.(Canvas.text ~back:bg Theme.bad "conflicts " <|> Paint.code ~back:bg f c) ])
        @
        match r.moves with
        | [] -> []
        | ms ->
            [
              I.(
                Canvas.text ~back:bg Theme.dim "moves "
                <|> Canvas.hjoin ~sep:(Canvas.space ~back:bg 2) (List.map (Paint.move ~back:bg f) ms));
            ]
      in
      ( status_cell,
        Canvas.Table.cell load_img,
        Canvas.Table.cell (Canvas.hjoin ~sep:(Canvas.space ~back:bg 2) ripple_parts) )

let pin_table (f : Frame.t) (x : Course.t) =
  match x.choice with
  | Took _ ->
      [ Canvas.text ~back:bg Theme.dim "  History is fixed — taken courses cannot be rescheduled." ]
  | _ ->
      let headers =
        [
          Canvas.Table.text ~back:bg " ";
          Canvas.Table.text ~back:bg ~attr:Theme.dim "Semester";
          Canvas.Table.text ~back:bg ~attr:Theme.dim "Outcome";
          Canvas.Table.text ~back:bg ~attr:Theme.dim "Resulting load";
          Canvas.Table.text ~back:bg ~attr:Theme.dim "Solver ripple / notes";
        ]
      in
      let row_of t =
        let current = slot x = Some t in
        let marker =
          Canvas.Table.text ~back:bg
            ~attr:(if current then Theme.strong else Theme.dim)
            (if current then "●" else " ")
        in
        let sem_c =
          Canvas.Table.cell
            (Paint.sem ~back:bg ~form:`Full
               ~attr:(if current then Theme.strong else Theme.dim)
               f.p t)
        in
        let st_c, load_c, ripple_c = status_and_load f x t in
        [ marker; sem_c; st_c; load_c; ripple_c ]
      in
      let rows = headers :: List.map row_of (Profile.future f.p) in
      let ws = Canvas.Table.widths rows in
      List.map (Canvas.Table.row ~back:bg ws) rows

let constraint_table items =
  let rows = List.map (Paint.constraint_cells ~back:bg) items in
  let ws = Canvas.Table.widths rows in
  List.map (fun r -> I.(Canvas.space ~back:bg 2 <|> Canvas.Table.row ~back:bg ws r)) rows

let overlay (f : Frame.t) size screen =
  let footer =
    Canvas.hjoin ~sep:(Canvas.space ~back:bg 3)
      [
        Paint.key_hint ~back:bg "↑↓" "course";
        Paint.key_hint ~back:bg "←→" "pin semester";
        Paint.key_hint ~back:bg "Space" "cycle";
        Paint.key_hint ~back:bg "a" "unpin";
        Paint.key_hint ~back:bg "F1" "help";
        Paint.key_hint ~back:bg "c/Esc" "close";
      ]
  in
  let global_items = Constraint.plan_constraints f.w f.cs f.projection f.problems in
  match f.selected with
  | None ->
      let rows =
        [
          Canvas.text ~back:bg Theme.dim "No course selected";
          I.void 0 1;
          Canvas.text ~back:bg Theme.accent_bold "Global solver constraints";
        ]
        @ constraint_table global_items
      in
      Popup.overlay ~title:"Solver & Constraints" ~footer ~max_width:108 size rows screen
  | Some x ->
      let subtitle =
        let cur =
          match slot x with
          | Some t when chosen x ->
              [
                Canvas.text ~back:bg Theme.dim " · ";
                Paint.sem ~back:bg ~form:`Full f.p t;
                Canvas.space ~back:bg 1;
                Paint.load ~back:bg f.p (Plan.sem_ects f.cs t);
              ]
          | _ -> []
        in
        I.hcat
          ([
             Paint.code ~back:bg f (code x);
             Canvas.space ~back:bg 1;
             Canvas.text ~back:bg Theme.dim (Paint.choice_mode x.choice);
           ]
          @ cur)
      in
      let header =
        I.hcat
          [
            Canvas.text ~back:bg Theme.bold x.info.name;
            Canvas.text ~back:bg Theme.dim
              (Printf.sprintf "  ·  %d ECTS  ·  %s" (ects x) (Category.name x.counts.id));
          ]
      in
      let course_items = Constraint.course_constraints f.w f.idx f.cs x in
      let rows =
        [ header; I.void 0 1; Canvas.text ~back:bg Theme.accent_bold ("Constraints for " ^ Paint.code_name (code x)) ]
        @ constraint_table course_items
        @ [ I.void 0 1; Canvas.text ~back:bg Theme.accent_bold "If pinned to another semester" ]
        @ pin_table f x
        @ [ I.void 0 1; Canvas.text ~back:bg Theme.accent_bold "Global solver invariants" ]
        @ constraint_table global_items
      in
      Popup.overlay ~title:"Solver & Constraints" ~subtitle ~footer ~max_width:108 size rows screen
