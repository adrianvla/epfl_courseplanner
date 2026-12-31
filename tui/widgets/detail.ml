open Notty
open Course

(* ══ detail: the selected course — identity, diagnostics, and prerequisites ══ *)
let placement_summary (f : Frame.t) (x : Course.t) =
  match (x.choice, slot x) with
  | Out, _ -> "not chosen"
  | Took t, _ -> (
      match Code.Map.find_opt (code x) f.grades with
      | None -> "taken in " ^ Paint.sem_text ~form:`Full f.p t
      | Some g ->
          let out_s =
            match Grade.outcome f.grades f.cs x with
            | Grade.Passed -> "passed"
            | Grade.Compensated -> "compensated"
            | Grade.Failed -> "failed (0 ECTS)"
            | Grade.Ungraded -> ""
          in
          Printf.sprintf "taken %s · grade %s (%s)" (Paint.sem_text ~form:`Short f.p t)
            (Grade.show g) out_s)
  | Want { pin = Some _; sure }, Some t ->
      Printf.sprintf "%s, pinned to %s"
        (if sure then "in" else "maybe")
        (Paint.sem_text ~form:`Full f.p t)
  | Want { sure; _ }, Some t ->
      Printf.sprintf "%s, lands in %s"
        (if sure then "in" else "maybe")
        (Paint.sem_text ~form:`Full f.p t)
  | Want _, None -> "chosen, nowhere ahead can take it"

let interest_summary (f : Frame.t) (x : Course.t) =
  let g = f.w.prereqs in
  match (Code.Map.find_opt (code x) f.st.ratings, Rating.lifted_by g f.st.ratings (code x)) with
  | Some o, Some (by, r) ->
      Some
        (I.hcat
           [
             Canvas.text Theme.dim
               (Printf.sprintf "interest %s→%s via " (Rating.show o) (Rating.show r));
             Paint.code f by;
           ])
  | None, Some (by, r) ->
      Some
        (I.hcat
           [
             Canvas.text Theme.dim (Printf.sprintf "interest %s via " (Rating.show r));
             Paint.code f by;
           ])
  | Some o, None -> Some (Canvas.text Theme.dim ("interest " ^ Rating.show o))
  | None, None -> None

let slot_text (s : Slot.t) =
  Printf.sprintf "%s %d–%d" (Slot.day_name s.day) s.start s.stop

let constraint_detail (f : Frame.t) (ev : Plan_constraint.eval) w h =
  let kind_str, kind_attr =
    if ev.rule.hard then ("hard", Theme.accent) else ("soft", Theme.dim)
  in
  let alert_kind =
    if Plan_constraint.is_clash_rule ev.rule then Frame.Clash else Frame.Rule
  in
  let stat_glyph, stat_attr = Paint.eval_status_badge f ~flash:true ev in
  let title_img =
    match ev.rule.label with
    | Some lbl ->
        I.(
          Canvas.text Theme.bold lbl
          <|> Canvas.text Theme.dim "  ("
          <|> Paint.filter_expr ev.rule.source
          <|> Canvas.text Theme.dim ")")
    | None -> Paint.filter_expr ev.rule.source
  in
  let header =
    Canvas.hjoin ~sep:(Canvas.space 2)
      [
        I.(
          Canvas.text stat_attr stat_glyph
          <|> Canvas.space 1
          <|> Canvas.text kind_attr kind_str
          <|> Canvas.space 1
          <|> title_img);
        Canvas.text
          (match ev.status with
          | Satisfied -> Theme.good
          | Disabled -> Theme.dim
          | Violated -> Theme.bad
          | Advisory -> Theme.warn)
          ev.detail;
        Canvas.text Theme.dim "e edit · f filter in catalogue · Space on/off · t hard/soft";
      ]
  in
  let conflict_items =
    match (ev.status, ev.rule.spec) with
    | Disabled, _ ->
        [ Canvas.text Theme.dim "Constraint is off — press Space to re-enable." ]
    | Satisfied, Plan_constraint.Prefer ps ->
        [
          Canvas.text Theme.good
            ("Calendar override funnel (first match wins overlapping cells): "
            ^ String.concat " > " (List.map Filter.to_infix ps));
        ]
    | Satisfied, _ when ev.breakdown <> [] ->
        [
          Canvas.flow ~gap:2 w
            (List.map
               (fun (ck : Plan_constraint.cat_check) ->
                 Canvas.text (if ck.ok then Theme.good else Theme.bad)
                   (Printf.sprintf "%s %s" (Category.name ck.cat.id) ck.detail))
               ev.breakdown);
        ]
    | Satisfied, _ ->
        [ Canvas.text Theme.good "All chosen future courses and semesters satisfy this constraint." ]
    | _, Plan_constraint.Degree_rule _ when ev.breakdown <> [] ->
        List.map
          (fun (ck : Plan_constraint.cat_check) ->
            Canvas.text (if ck.ok then Theme.dim else Theme.bad)
              (Printf.sprintf "%s %s" (Category.name ck.cat.id) ck.detail))
          ev.breakdown
    | _, Plan_constraint.Max_load cap ->
        Profile.future f.p
        |> List.filter_map (fun t ->
            let n = Plan.sem_ects ~grades:f.grades f.cs t in
            if n > cap then
              Some
                (I.hcat
                   [
                     Canvas.text (Theme.rule_flash_code f.m.flash_on)
                       (Paint.sem_text ~form:`Short f.p t);
                     Canvas.text Theme.warn
                       (Printf.sprintf " %d/%d (+%d ECTS)" n cap (n - cap));
                   ])
            else None)
    | _, Plan_constraint.No_clash pred ->
        let relevant = Plan_constraint.clash_relevant f.p f.idx pred in
        Profile.span f.p
        |> List.concat_map (fun t ->
            Week.clash_spans ~relevant (Week.of_semester f.cs t)
            |> List.map (Paint.clash_span ~sem:t f))
    | _, (Plan_constraint.Prereqs_met | Plan_constraint.Recommended_met | Plan_constraint.Offered)
      when ev.problems <> [] ->
        List.map
          (fun (pr : Check.problem) ->
            I.(Paint.code f pr.code <|> Canvas.text Theme.dim (": " ^ pr.text)))
          ev.problems
    | _, _ ->
        List.map
          (fun c ->
            match Code.Map.find_opt c f.idx with
            | None -> Paint.code f c
            | Some x ->
                let sem_part =
                  match slot x with
                  | Some t -> Paint.sem_text ~form:`Short f.p t
                  | None -> "unplaced"
                in
                let bad_slots = Constraint_query.offending_slots f.p f.idx x ev in
                let reason =
                  if bad_slots <> [] then
                    sem_part ^ " " ^ String.concat ", " (List.map slot_text bad_slots)
                  else sem_part ^ " · " ^ Category.name x.counts.id
                in
                I.(Paint.code f c <|> Canvas.text Theme.dim (" (" ^ reason ^ ")")))
          ev.violators
  in
  let body =
    if h <= 1 then [ header ]
    else
      let prefix =
        match ev.status with
        | Violated | Advisory ->
            if alert_kind = Frame.Clash then Canvas.text Theme.bad "Clashes:"
            else Canvas.text Theme.rule_badge "Conflicts:"
        | Satisfied | Disabled -> I.empty
      in
      let lines =
        match ev.status with
        | Violated | Advisory ->
            Canvas.flow ~gap:2 w (prefix :: conflict_items)
        | Satisfied | Disabled -> I.vcat conflict_items
      in
      [ header; lines ]
  in
  Canvas.fit w h (I.vcat body)

let detail (f : Frame.t) w h =
  match f.focused_constraint with
  | Some ev -> constraint_detail f ev w h
  | None -> (
  match f.selected with
  | None -> Canvas.fit w h (Canvas.text Theme.dim "No course selected")
  | Some x ->
      let g = f.w.prereqs in
      let sep = Canvas.text Theme.dim " · " in
      let plan_tag =
        match
          List.find_opt (Course.plan_matches f.p.program) x.info.plans
        with
        | Some r ->
            [ Canvas.text Theme.dim (Printf.sprintf "%s: %s" r.section r.block) ]
        | None -> []
      in
      let header =
        Canvas.hjoin ~sep:(Canvas.space 2)
          [
            I.(
              Paint.code ~force_code:true f (code x)
              <|> Canvas.space 2
              <|> Canvas.text Theme.bold x.info.name);
            Canvas.hjoin ~sep
              ([
                 Canvas.text Theme.dim (placement_summary f x);
                 Canvas.text Theme.dim (Printf.sprintf "%d ECTS" (ects x));
                 Canvas.text Theme.dim (Category.name x.counts.id);
               ]
              @ plan_tag
              @ Option.to_list (interest_summary f x));
          ]
      in
      let inside (e : Prereq.edge) =
        List.exists (fun c -> Code.Map.mem c f.idx) e.before
      in
      let into = Prereq.into g (code x) in
      let earlier =
        match List.filter (fun e -> not (inside e)) into with
        | [] -> []
        | es ->
            [
              I.hcat
                [
                  Canvas.text Theme.dim
                    ("← earlier: " ^ String.concat ", " (List.map Check.alternatives es));
                  Paint.prereq_mark f x (List.hd es);
                ];
            ]
      in
      let edges =
        List.map (Paint.prereq_incoming f x) (List.filter inside into)
        @ earlier
        @ List.map (Paint.prereq_outgoing f) (Prereq.out_of g (code x))
      in
      let h_ = Frame.health_of f (code x) in
      let moves =
        match f.latest_moves with
        | [] -> []
        | ms ->
            [
              I.hcat
                [
                  Canvas.text Theme.warn "moved ";
                  Canvas.hjoin ~sep:(Canvas.space 2) (List.map (Paint.move f) ms);
                ];
            ]
      in
      let attempts_note =
        match Code.Map.find_opt (code x) f.st.attempts with
        | Some (_ :: _ as atts) ->
            let s =
              atts
              |> List.map (fun (a : Edit.attempt) ->
                  Printf.sprintf "%s (%s)" (Sem.to_string a.sem) (Grade.show a.grade))
              |> String.concat ", "
            in
            [ Canvas.text Theme.warn ("past attempts: " ^ s) ]
        | _ -> []
      in
      let whatif_note =
        match (x.choice, Code.Map.find_opt (code x) f.grades) with
        | Want _, Some g ->
            [
              Canvas.text (Theme.of_grade_outcome (Grade.outcome f.grades f.cs x))
                ("what-if grade " ^ Grade.show g);
            ]
        | _ -> []
      in
      let diagnostics =
        whatif_note
        @ attempts_note
        @ List.map Paint.problem (Check.of_course f.problems (code x))
        @ (match Health.explain h_ with
          | Some why -> [ Canvas.text (Theme.of_health h_.level) why ]
          | None -> [])
        @ (match Code.Map.find_opt (code x) f.st.notes with
          | Some n -> [ Canvas.text Theme.warn ("? " ^ Note_text.summary n) ]
          | None -> [])
        @ moves
      in
      let body =
        if h <= 1 then [ header ]
        else if h = 2 then [ header; Canvas.flow ~gap:2 w (diagnostics @ edges) ]
        else
          let diag_lines =
            if diagnostics = [] then [] else [ Canvas.flow ~gap:2 w diagnostics ]
          in
          let edge_lines =
            if edges = [] then [] else [ Canvas.flow ~gap:2 w edges ]
          in
          (header :: diag_lines) @ edge_lines
      in
      Canvas.fit w h (I.vcat body))
