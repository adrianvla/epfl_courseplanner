open Course

let check ok label = if not ok then failwith ("FAIL: " ^ label)
let world, edits, layouts = Load.folder ~widgets:Widgets.names "../data"
let initial = App.init world edits layouts

let type_rule m text =
  String.fold_left
    (fun m c -> App.update m (Rule_editor_action (Insert (Uchar.of_char c))))
    m text

let () =
  (* ── single source of truth for widget names ── *)
  check (Widgets.names = Layout_spec.default_widgets)
    "Widgets.names matches Layout_spec.default_widgets";

  (* ── sections & display labels loaded purely from config.sexp ── *)
  let ba_ids = List.map (fun (s : Program.section_info) -> s.id) world.available.bachelors in
  let ma_ids = List.map (fun (s : Program.section_info) -> s.id) world.available.masters in
  check (List.mem "SC" ba_ids && List.mem "IN" ba_ids) "bachelor sections from config.sexp";
  check (List.mem "IN" ma_ids && List.mem "SC" ma_ids) "master sections from config.sexp";
  check (List.mem "SHS" world.available.shared) "shared plans from config.sexp";

  (* ── switching section reclassifies blocks purely from study-plan data ── *)
  let find_course cs s = List.find (fun x -> Code.to_string (code x) = s) cs in
  check (Category.name (find_course (App.courses initial) "COM-202").counts.id = "block-a")
    "COM-202 is block-a in SC";
  let picker = App.update initial Program_open in
  let switched = App.update picker (Program_cycle 1) in
  check ((App.state switched).program.bachelor = "IN") "cycled bachelor section to IN";
  check (Category.name (find_course (App.courses switched) "COM-202").counts.id = "option")
    "COM-202 becomes option in IN";
  check (Category.name (find_course (App.courses switched) "CS-214").counts.id = "block-a")
    "CS-214 becomes block-a in IN";
  check ((App.state (App.update switched Undo)).program.bachelor = "SC")
    "Undo reverts section switch";

  (* ── unified editable constraints list: 6 plan constraints + 15 degree rules = 21 unified rows ── *)
  let m = App.update initial Constraints in
  let n_init = List.length (App.state m).constraints in
  check (m.focus = "constraints" && m.overlay = None) "c focuses constraints list";
  check (n_init = 6 + List.length world.rules)
    "unified constraints include plan constraints (incl. no-clash & prefer) + all degree rules";
  check (m.rule_cursor = 0) "cursor starts on row 0: max-load 42";

  (* 1. Edit built-in (max-load 42) -> (max-load 36) and verify solver updates live! *)
  let editing_cap = App.update m Rule_edit in
  let cleared_cap = App.update editing_cap (Rule_editor_action Clear) in
  let cap36 = App.update (type_rule cleared_cap "(max-load 36)") Rule_editor_apply in
  check ((Frame.of_model cap36).p.max_load = Some 36)
    "editing (max-load 42) -> (max-load 36) updates live solver cap";

  (* 2. Toggle row 0 on/off with Space *)
  let disabled_cap = App.update m Rule_toggle in
  check (not (List.hd (App.state disabled_cap).constraints).enabled)
    "Space disables (max-load 42)";
  check ((Frame.of_model disabled_cap).p.max_load = None)
    "disabling (max-load 42) removes solver cap (None, never max_int)";
  let _, img_uncapped = View.draw disabled_cap (170, 52) in
  let buf_u = Buffer.create 8192 in
  Notty.Render.to_buffer buf_u Notty.Cap.dumb (0, 0) (170, 52) img_uncapped;
  let rendered_uncapped = Buffer.contents buf_u in
  let max_int_str = string_of_int max_int in
  let has_max_int =
    let n = String.length max_int_str and m_len = String.length rendered_uncapped in
    let rec go i =
      i + n <= m_len && (String.sub rendered_uncapped i n = max_int_str || go (i + 1))
    in
    go 0
  in
  check (not has_max_int) "uncapped rendering never leaks max_int";

  (* 3. Toggle row 0 hard/soft with t *)
  let soft_cap = App.update m Rule_toggle_hard in
  check (not (List.hd (App.state soft_cap).constraints).hard)
    "t switches (max-load 42) to soft";

  (* 4. Move cursor down to row 5 (recommended-met) and filter violators with f *)
  let at_rec =
    m
    |> (fun x -> App.update x Rule_down)
    |> (fun x -> App.update x Rule_down)
    |> (fun x -> App.update x Rule_down)
    |> (fun x -> App.update x Rule_down)
    |> fun x -> App.update x Rule_down
  in
  check (at_rec.rule_cursor = 5) "Down moves across unified constraint rows";
  let filt_rec = App.update at_rec Rule_filter_violators in
  check (filt_rec.focus = "catalogue" && filt_rec.filter.source <> "")
    "f on recommended-met filters catalogue to violating courses";

  (* 5. Delete a built-in constraint with d, then Undo restores it *)
  let deleted = App.update at_rec Rule_delete in
  check (List.length (App.state deleted).constraints = n_init - 1)
    "d deletes selected constraint";
  check (List.length (App.state (App.update deleted Undo)).constraints = n_init)
    "u restores deleted constraint";

  (* 5b. Degree rule inside unified constraints (row 5 = BA · Block A) is filterable with f! *)
  let at_block_a = App.update at_rec Rule_down in
  let filt_ba = App.update at_block_a Rule_filter_violators in
  check (filt_ba.focus = "catalogue" && filt_ba.filter.source = "block a")
    "f on unified degree rule BA · Block A filters catalogue to block a";

  (* ── orthogonal expression language: block/core, start/end De Morgan duality, before/after ── *)
  let parse = Filter_format.parse ~profile:world.profile world.categories in
  check (parse "(block a)" = parse "(is block-a)") "(block a) maps cleanly to block-a";
  check (parse "(core cg)" = parse "(is core-cg)") "(core cg) maps cleanly to core-cg";
  let f0 = Frame.of_model initial in
  let start_ge9 = Result.get_ok (parse "(start >= 9)") in
  let not_start_lt9 = Result.get_ok (parse "(not (start < 9))") in
  let end_le18 = Result.get_ok (parse "(end <= 18)") in
  let not_end_gt18 = Result.get_ok (parse "(not (end > 18))") in
  List.iter
    (fun x ->
      check
        (Filter.matches ~idx:f0.idx f0.p start_ge9 x
        = Filter.matches ~idx:f0.idx f0.p not_start_lt9 x)
        "De Morgan duality: (start >= 9) == (not (start < 9))";
      check
        (Filter.matches ~idx:f0.idx f0.p end_le18 x
        = Filter.matches ~idx:f0.idx f0.p not_end_gt18 x)
        "De Morgan duality: (end <= 18) == (not (end > 18))")
    f0.cs;
  let before_ma2 = Result.get_ok (parse "(before MA2)") in
  let after_com202 = Result.get_ok (parse "(after COM-202)") in
  let com300 = find_course f0.cs "COM-300" in
  check (Filter.matches ~idx:f0.idx f0.p before_ma2 com300) "COM-300 (BA5) is (before MA2)";
  check (Filter.matches ~idx:f0.idx f0.p after_com202 com300)
    "COM-300 (BA5) is (after COM-202) (BA4)";

  (* 6. Add a new custom expression constraint (not (day fri)) as hard *)
  let with_rule =
    let m1 = App.update m Rule_new in
    let m2 = type_rule m1 "(not (day fri))" in
    let m3 = App.update m2 Rule_editor_toggle_hard in
    App.update m3 Rule_editor_apply
  in
  check (List.length (App.state with_rule).constraints = n_init + 1)
    "n adds new constraint to unified list";
  let f_rule = Frame.of_model with_rule in
  check
    (List.exists
       (fun (pr : Check.problem) ->
         pr.severity = Blocking
         && String.starts_with ~prefix:"violates (not (day fri))" pr.text)
       f_rule.problems)
    "hard (not (day fri)) flows into World.problems";
  let filt_fri = App.update with_rule Rule_filter_violators in
  check (filt_fri.focus = "catalogue" && filt_fri.filter.source <> "")
    "f on (not (day fri)) filters catalogue to Friday courses";

  (* ── bulk sift & single-step undo ── *)
  let blk = App.update initial Next_block_filter in
  let all_maybe = App.update blk Bulk_maybe in
  check (App.courses (App.update all_maybe Undo) = App.courses blk)
    "one Undo reverses whole Bulk_maybe batch";

  (* ── rendering invariants across all 3 layouts × overlays × sizes ── *)
  let weeks_m = App.update initial Next_layout in
  let constr_layout = App.update weeks_m Next_layout in
  let states =
    [
      ("planner", initial);
      ("planner-constraints", with_rule);
      ("weeks", weeks_m);
      ("constraints-full", { with_rule with current = constr_layout.current; focus = "constraints" });
      ("program-picker", picker);
      ("timeline-editor", App.update initial Timeline_open);
      ("constraint-edit", editing_cap);
      ("help", App.update initial Toggle_help);
      ("filter", App.update initial Filter_start);
    ]
  in
  let sizes = [ (180, 48); (170, 52); (170, 64); (132, 38); (80, 24); (40, 12); (24, 7) ] in
  List.iter
    (fun (label, st) ->
      List.iter
        (fun ((w, h) as size) ->
          let _, img = View.draw st size in
          check
            (Notty.I.width img = w && Notty.I.height img = h)
            (Printf.sprintf "%s at %dx%d" label w h))
        sizes)
    states;

  (* ── content-aware column reclamation: calendar expands to full 1-hour 8..18 grid ── *)
  let f_init = Frame.of_model initial in
  let hrs = Weeks.overview_hours f_init in
  check (List.hd hrs = 8 && List.hd (List.rev hrs) >= 18)
    "overview_hours covers full day through 18:00–19:00";
  let bw, bh = View.body (170, 52) in
  let cal_size =
    Layout.size_of ~measure:(View.measure f_init) ~fit:(View.fit f_init) "calendar"
      (App.layout initial) bw bh
  in
  let dag_size =
    Layout.size_of ~measure:(View.measure f_init) ~fit:(View.fit f_init) "dag"
      (App.layout initial) bw bh
  in
  (match (cal_size, dag_size) with
  | Some (cw, ch), Some (dw, dh) ->
      check
        (ch >= Weeks.overview_desired_height f_init cw + 1)
        (Printf.sprintf "calendar gets full 1-hour height at 170x52 (got %d, want >= %d)" ch
           (Weeks.overview_desired_height f_init cw + 1));
      check
        (dh <= Dag_view.natural_height f_init dw + 2)
        (Printf.sprintf "dag stays tight without dead black void (got %d, natural %d)" dh
           (Dag_view.natural_height f_init dw))
  | _ -> check false "calendar and dag present in planner layout");

  (* Even when compressed on a tight screen, calendar never drops the end of the day (18) *)
  let _, img_tight = View.draw initial (132, 34) in
  let buf = Buffer.create 4096 in
  Notty.Render.to_buffer buf Notty.Cap.dumb (0, 0) (132, 34) img_tight;
  let rendered_tight = Buffer.contents buf in
  let _, img_tall = View.draw initial (170, 52) in
  let buf2 = Buffer.create 8192 in
  Notty.Render.to_buffer buf2 Notty.Cap.dumb (0, 0) (170, 52) img_tall;
  let rendered_tall = Buffer.contents buf2 in
  check (String.length rendered_tight > 0 && String.length rendered_tall > 0)
    "rendered buffers non-empty";
  let has_hour_label s hr =
    let needle = Printf.sprintf " %2d " hr in
    let nlen = String.length needle and slen = String.length s in
    let rec find i =
      if i + nlen > slen then false
      else if String.sub s i nlen = needle then true
      else find (i + 1)
    in
    find 0
  in
  List.iter
    (fun hr ->
      check (has_hour_label rendered_tall hr)
        (Printf.sprintf "full 1-hour calendar at 170x52 shows hour %d" hr))
    [ 8; 9; 10; 11; 12; 13; 14; 15; 16; 17; 18 ];
  check
    (List.exists
       (fun bin -> List.mem 18 bin)
       (Weeks.bin_hours ~max_rows:5 hrs))
    "compressed bin_hours still covers 18:00–19:00";

  (* On tall screens, excess height sits below the last pane instead of opening gaps between panes *)
  let bw_tall, bh_tall = View.body (180, 64) in
  let check_tight name max_extra =
    match
      Layout.size_of ~measure:(View.measure f_init) ~fit:(View.fit f_init) name
        (App.layout initial) bw_tall bh_tall
    with
    | Some (w, h) ->
        let nat = Option.get (Widgets.content_height f_init name w) in
        check
          (h <= nat + 1 + max_extra)
          (Printf.sprintf "%s stays tight at 180x64 (got %d, natural %d)" name h nat)
    | None -> check false (name ^ " present in planner")
  in
  check_tight "dag" 1;
  check_tight "calendar" 1;

  (* ── constraint conflict spotlight, amber calendar zones, and flash pulsing ── *)
  let m_c = App.update initial Constraints in
  let m_start9 =
    let m1 = App.update m_c Rule_new in
    let m2 = type_rule m1 "(start >= 9)" in
    (* Live preview BEFORE pressing Enter already spotlights 8am forbidden zone! *)
    let f_live = Frame.of_model m2 in
    check (Option.is_some f_live.focused_constraint)
      "typing valid constraint in editor previews conflicts live";
    let ba4 = List.hd (Profile.future f_live.p) in
    check (Frame.cell_zone f_live ba4 Slot.Mon [ 8 ] = `Focused)
      "live preview of (start >= 9) marks Mon 8:00 as Focused amber zone";
    check (Frame.cell_zone f_live ba4 Slot.Mon [ 10 ] = `None)
      "live preview of (start >= 9) leaves Mon 10:00 clean";
    App.update m2 Rule_editor_apply
  in
  let f_s9 = Frame.of_model m_start9 in
  let ba4 = List.hd (Profile.future f_s9.p) in
  check (Frame.should_pulse f_s9)
    "focused violated (start >= 9) activates conflict flash pulsing";
  check (Frame.cell_zone f_s9 ba4 Slot.Tue [ 8 ] = `Focused)
    "focused (start >= 9) highlights 8:00 zone across semesters";
  check (not (Code.Set.is_empty f_s9.focused_violators))
    "focused (start >= 9) identifies conflicting courses";
  (* Tick flips flash_on cleanly, and next user key resets flash_on = true *)
  let m_tick = App.update m_start9 Tick in
  check (not m_tick.flash_on) "Tick toggles flash_on phase";
  check (App.update m_tick Rule_up).flash_on "moving cursor resets flash_on = true";
  (* Return to catalogue: (start >= 9) remains visible ambiently as yellow/amber zone *)
  let m_ambient = App.update m_start9 Constraints in
  let f_amb = Frame.of_model m_ambient in
  check (f_amb.focused_constraint = None) "leaving constraints clears focused spotlight";
  check (Frame.cell_zone f_amb ba4 Slot.Mon [ 8 ] = `Ambient)
    "enabled (start >= 9) stays visible ambiently on calendar while browsing catalogue";
  check (Frame.cell_zone f_amb ba4 Slot.Mon [ 10 ] = `None)
    "ambient (start >= 9) leaves 10:00 clean";
  (* Focused conflict detail renders conflict breakdown in detail bar *)
  let _, img_conf = View.draw m_start9 (170, 52) in
  let buf_c = Buffer.create 8192 in
  Notty.Render.to_buffer buf_c Notty.Cap.dumb (0, 0) (170, 52) img_conf;
  let rendered_conf = Buffer.contents buf_c in
  let has_substr s sub =
    let n = String.length sub and m = String.length s in
    let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
    go 0
  in
  check (has_substr rendered_conf "Conflicts:")
    "detail bar shows live Conflicts breakdown when focused on violated constraint";
  check (has_substr rendered_conf "!! rule")
    "calendar legend documents !! rule amber/orange indicator";

  (* Kleene soundness for compound rules: (implies (day fri) (end <= 12)) *)
  let fri_noon =
    Result.get_ok
      (Filter_format.parse ~profile:world.profile world.categories
         "(implies (day fri) (end <= 12))")
  in
  check
    (Filter.eval_time ~sem:ba4 world.profile Slot.Fri ~start:14 ~stop:15 fri_noon
    = Some false)
    "(implies (day fri) (end <= 12)) forbids Fri 14–15";
  check
    (Filter.eval_time ~sem:ba4 world.profile Slot.Fri ~start:10 ~stop:11 fri_noon
    <> Some false)
    "(implies (day fri) (end <= 12)) allows Fri 10–11";
  check
    (Filter.eval_time ~sem:ba4 world.profile Slot.Mon ~start:14 ~stop:15 fri_noon
    <> Some false)
    "(implies (day fri) (end <= 12)) allows Mon 14–15";

  (* Per-slot quantifiers: exercises allowed before 10, lectures & labs must start >= 10 *)
  let no_early_lec_lab =
    Result.get_ok
      (Filter_format.parse ~profile:world.profile world.categories
         "(every-slot (any (slot exercises) (start >= 10)))")
  in
  let no_early_implies =
    Result.get_ok
      (Filter_format.parse ~profile:world.profile world.categories
         "(every-slot (implies (any (slot lab) (slot lecture)) (start >= 10)))")
  in
  let no_early_dual =
    Result.get_ok
      (Filter_format.parse ~profile:world.profile world.categories
         "(not (any-slot (all (any (slot lab) (slot lecture)) (start < 10))))")
  in
  (* Slot-level calendar evaluation: 8am lecture/lab flagged, 8am exercises clean! *)
  check
    (Filter.eval_time ~sem:ba4 ~kind:Slot.Lecture world.profile Slot.Mon ~start:8 ~stop:10
       no_early_lec_lab
    = Some false)
    "every-slot flags 8am lecture";
  check
    (Filter.eval_time ~sem:ba4 ~kind:Slot.Lab world.profile Slot.Tue ~start:9 ~stop:11
       no_early_lec_lab
    = Some false)
    "every-slot flags 9am lab";
  check
    (Filter.eval_time ~sem:ba4 ~kind:Slot.Exercises world.profile Slot.Mon ~start:8 ~stop:10
       no_early_lec_lab
    <> Some false)
    "every-slot allows 8am exercises";
  check
    (Filter.eval_time ~sem:ba4 ~kind:Slot.Lecture world.profile Slot.Mon ~start:10 ~stop:12
       no_early_lec_lab
    <> Some false)
    "every-slot allows 10am lecture";
  (* All three equivalent formulations agree on every course in the catalog *)
  List.iter
    (fun x ->
      let a = Filter.matches ~idx:f0.idx f0.p no_early_lec_lab x in
      let b = Filter.matches ~idx:f0.idx f0.p no_early_implies x in
      let c = Filter.matches ~idx:f0.idx f0.p no_early_dual x in
      check (a = b && b = c)
        ("every-slot / implies / not-any-slot agree on " ^ Code.to_string (code x)))
    f0.cs;
  (* Verify a real course with an 8am exercise and >=10 lecture passes, while an 8am lecture fails *)
  let sample = List.hd f0.cs in
  let early_ex_ok =
    {
      sample with
      info =
        {
          sample.info with
          slots =
            [
              { day = Slot.Mon; start = 8; stop = 10; kind = Slot.Exercises };
              { day = Slot.Wed; start = 10; stop = 12; kind = Slot.Lecture };
            ];
        };
    }
  in
  let early_lec_bad =
    {
      sample with
      info =
        {
          sample.info with
          slots =
            [
              { day = Slot.Mon; start = 8; stop = 10; kind = Slot.Lecture };
              { day = Slot.Wed; start = 14; stop = 16; kind = Slot.Exercises };
            ];
        };
    }
  in
  check (Filter.matches ~idx:f0.idx f0.p no_early_lec_lab early_ex_ok)
    "course with 8am exercises + 10am lecture passes";
  check (not (Filter.matches ~idx:f0.idx f0.p no_early_lec_lab early_lec_bad))
    "course with 8am lecture + 14pm exercises fails";

  (* ── clean student-friendly infix syntax (no Lisp parens needed!) ── *)
  let infix_ex_or_10 = Result.get_ok (parse "exercises or start >= 10") in
  let infix_impl = Result.get_ok (parse "(lab or lecture) -> start >= 10") in
  let infix_not_fri_lab = Result.get_ok (parse "not (fri and lab)") in
  check (Filter.matches ~idx:f0.idx f0.p infix_ex_or_10 early_ex_ok)
    "infix `exercises or start >= 10` allows 8am exercises";
  check (not (Filter.matches ~idx:f0.idx f0.p infix_ex_or_10 early_lec_bad))
    "infix `exercises or start >= 10` rejects 8am lecture";
  check (Filter.matches ~idx:f0.idx f0.p infix_impl early_ex_ok)
    "infix `(lab or lecture) -> start >= 10` allows 8am exercises";
  check (not (Filter.matches ~idx:f0.idx f0.p infix_impl early_lec_bad))
    "infix `(lab or lecture) -> start >= 10` rejects 8am lecture";
  check
    (Filter.eval_time ~sem:ba4 ~kind:Slot.Lab world.profile Slot.Fri ~start:14 ~stop:16
       infix_not_fri_lab
    = Some false)
    "infix `not (fri and lab)` forbids Fri lab";
  check
    (Filter.eval_time ~sem:ba4 ~kind:Slot.Lecture world.profile Slot.Fri ~start:14 ~stop:16
       infix_not_fri_lab
    <> Some false)
    "infix `not (fri and lab)` allows Fri lecture";
  check
    (Filter_format.parse_constraint ~profile:world.profile world.categories "max-load 36"
    = Ok (Plan_constraint.Max_load 36))
    "infix `max-load 36` parses cleanly";

  (* ── standard timeline includes MA1 and interactive `T` editor merges/splits BA & MA live ── *)
  let future_tags = List.map (Profile.tag f0.p) (Profile.future f0.p) in
  check (List.mem "MA1" future_tags && List.mem "BA6" future_tags)
    "default timeline has both BA6 and MA1 (not user-specific overlap)";
  let tl_open = App.update initial Timeline_open in
  (* cursor 0 = BA3, 1 = BA4, 2 = BA5, 3 = BA6 -> press `m` to merge MA1 into BA6! *)
  let at_ba6 =
    tl_open
    |> (fun m -> App.update m (Timeline_step 1))
    |> (fun m -> App.update m (Timeline_step 1))
    |> fun m -> App.update m (Timeline_step 1)
  in
  let merged_ba6_ma1 = App.update at_ba6 (Timeline_merge false) in
  let f_overlap = Frame.of_model merged_ba6_ma1 in
  let overlap_tags = List.map (Profile.tag f_overlap.p) (Profile.future f_overlap.p) in
  check (List.mem "BA6/MA1" overlap_tags)
    "pressing m on BA6 in T editor merges MA1 into BA6 -> BA6/MA1 live";
  let split_back = App.update merged_ba6_ma1 Timeline_unmerge in
  check ((Frame.of_model split_back).p.merges = [])
    "pressing x in T editor unmerges BA6/MA1 cleanly";
  check ((Frame.of_model (App.update merged_ba6_ma1 Undo)).p.merges = [])
    "Undo reverts timeline merge";

  (* ── BA3 support (without propédeutique BA2) via `p` in T editor ── *)
  let span_tags = List.map (Profile.tag f0.p) (Profile.span f0.p) in
  check (List.hd span_tags = "BA3") "BA3 is always shown as first displayed semester";
  let plan_from_ba3 = App.update tl_open Timeline_set_start in
  let f_ba3 = Frame.of_model plan_from_ba3 in
  check (List.hd (List.map (Profile.tag f_ba3.p) (Profile.future f_ba3.p)) = "BA3")
    "pressing p on BA3 in T editor makes BA3 plannable";
  check (not (List.mem "BA2" (List.map (Profile.tag f_ba3.p) (Profile.span f_ba3.p))))
    "propédeutique BA2 is never shown when planning from BA3";

  (* Season-preserving merges: BA6+MA1, accelerated BA3+BA5 & BA4+BA6, and partial BA3+BA5 *)
  let with_merges ms =
    Profile.with_timeline f0.p { (Profile.timeline_of f0.p) with merges = ms }
  in
  let p_ba6_ma1 = with_merges [ { into_stage = BA 6; from_stage = MA 1 } ] in
  let s28 = Result.get_ok (Sem.of_string "S28") in
  let a28 = Result.get_ok (Sem.of_string "A28") in
  let a26 = Result.get_ok (Sem.of_string "A26") in
  let s27 = Result.get_ok (Sem.of_string "S27") in
  let a27 = Result.get_ok (Sem.of_string "A27") in
  check (Profile.tag p_ba6_ma1 s28 = "BA6/MA1" && s28.season = Sem.Spring)
    "BA6+MA1 merge lands on S28 (Spring)";
  check (Profile.tag p_ba6_ma1 a28 = "MA2" && a28.season = Sem.Autumn)
    "MA2 shifts to A28 (Autumn) after BA6+MA1 merge";
  check (Profile.is_master p_ba6_ma1 s28)
    "BA6/MA1 merge makes S28 master-eligible";

  let p_accel =
    with_merges
      [
        { into_stage = BA 3; from_stage = BA 5 };
        { into_stage = BA 4; from_stage = BA 6 };
      ]
  in
  check (Profile.tag p_accel a26 = "BA3/BA5" && a26.season = Sem.Autumn)
    "accelerated BA: BA3/BA5 stays Autumn (A26)";
  check (Profile.tag p_accel s27 = "BA4/BA6" && s27.season = Sem.Spring)
    "accelerated BA: BA4/BA6 stays Spring (S27)";
  check (Profile.tag p_accel a27 = "MA1" && a27.season = Sem.Autumn)
    "accelerated BA: MA1 shifts a full year earlier to A27 (Autumn preserved!)";
  check (Profile.of_tag p_accel "BA5" = Some a26)
    "accelerated BA: not-before BA5 resolves dynamically to A26";
  let com300 = find_course f0.cs "COM-300" in
  check (Course.restriction p_accel com300 a26 = None)
    "accelerated BA: Block C course COM-300 unlocks in BA3/BA5 (A26)";

  let p_partial = with_merges [ { into_stage = BA 3; from_stage = BA 5 } ] in
  check (Profile.of_tag p_partial "BA6" = Some s28 && s28.season = Sem.Spring)
    "partial merge BA3+BA5 never flips BA6 out of Spring (S28)";

  (* ── no-clash as a first-class FP constraint + Clash vs Rule differentiation ── *)
  let at_clash = App.update m Rule_down in
  let f_clash = Frame.of_model at_clash in
  check (Frame.focused_alert_kind f_clash = Some Frame.Clash)
    "focusing no-clash selects Clash alert kind (red)";
  check (Frame.focused_alert_kind (Frame.of_model m_start9) = Some Frame.Rule)
    "focusing (start >= 9) selects Rule alert kind (amber/orange)";
  let all_clash_count =
    Profile.future f_clash.p
    |> List.concat_map (Frame.sem_clash_spans f_clash)
    |> List.length
  in
  check (all_clash_count > 0) "default no-clash detects timetable clashes";
  (* Disabling no-clash turns off clash alerts everywhere *)
  let no_clash_off = App.update at_clash Rule_toggle in
  let f_off = Frame.of_model no_clash_off in
  let off_clash_count =
    Profile.future f_off.p |> List.concat_map (Frame.sem_clash_spans f_off) |> List.length
  in
  check (off_clash_count = 0) "disabling no-clash clears clash alerts across calendar";
  (* Editing no-clash -> `no-clash lecture` ignores exercises/lab clashes *)
  let lec_clash =
    at_clash
    |> (fun x -> App.update x Rule_edit)
    |> (fun x -> App.update x (Rule_editor_action Clear))
    |> (fun x -> type_rule x "no-clash lecture")
    |> fun x -> App.update x Rule_editor_apply
  in
  let f_lec = Frame.of_model lec_clash in
  let lec_clash_count =
    Profile.future f_lec.p |> List.concat_map (Frame.sem_clash_spans f_lec) |> List.length
  in
  check (lec_clash_count < all_clash_count)
    "editing `no-clash` -> `no-clash lecture` filters out exercise/lab clashes";
  (* Clash ON phase shows ××, Clash OFF phase reveals underlying slots *)
  let _, img_on = View.draw at_clash (170, 52) in
  let _, img_off = View.draw (App.update at_clash Tick) (170, 52) in
  let render_str img =
    let b = Buffer.create 8192 in
    Notty.Render.to_buffer b Notty.Cap.dumb (0, 0) (170, 52) img;
    Buffer.contents b
  in
  let count_substr s sub =
    let n = String.length sub and m = String.length s in
    let rec go acc i =
      if i + n > m then acc
      else if String.sub s i n = sub then go (acc + 1) (i + n)
      else go acc (i + 1)
    in
    go 0 0
  in
  let s_on = render_str img_on and s_off = render_str img_off in
  check (count_substr s_on "××" > 1 && count_substr s_off "××" = 1)
    "clashes flash ×× on phase ON and reveal underlying lecture/exercises/lab on phase OFF (only legend keeps ××)";
  check (has_substr s_on "Clashes:") "detail bar shows live Clashes breakdown on no-clash";

  (* Multi-week flashing preview: selecting a course flashes ▒▒ / ×? on OTHER eligible
     semesters when flash_on = true, and reveals the clean underlying schedule on flash_on = false *)
  let com202 = Result.get_ok (Code.of_string "COM-202") in
  let m_com202 = { initial with cursor = Some com202 } in
  let s_prev_on = render_str (snd (View.draw m_com202 (170, 52))) in
  let s_prev_off = render_str (snd (View.draw (App.update m_com202 Tick) (170, 52))) in
  check (count_substr s_prev_on "▒▒" > 1 && count_substr s_prev_off "▒▒" = 1)
    "selecting COM-202 flashes ▒▒ preview on other Spring weeks on phase ON and clears on phase OFF";
  check (has_substr s_prev_on "─┼──→" && has_substr s_prev_on "─┬──→")
    "dag widget draws real Unicode merge (─┼──→) and fork (─┬──→) prerequisite graph";
  let m_out = App.update (App.update m_com202 Cycle) Cycle in
  check ((Option.get (App.selected m_out)).choice = Out) "COM-202 deactivated to Out";
  let s_out_off = render_str (snd (View.draw (App.update m_out Tick) (170, 52))) in
  check (count_substr s_out_off "≡≡" = 1 && count_substr s_out_off "▒▒" = 1)
    "deactivated course never leaves permanent solid ≡≡ or ▒▒ on calendar on phase OFF";

  (* ── semester-strip constraint dots (Fit_ok / Fit_warn / Fit_bad) & bidirectional flashing ── *)
  let m_hard_before_ma1 =
    let m1 = App.update (App.update initial Constraints) Rule_new in
    let m2 = type_rule m1 "block c -> before MA1" in
    let m3 = App.update m2 Rule_editor_toggle_hard in
    let m4 = App.update m3 Rule_editor_apply in
    App.update m4 Constraints (* return focus to catalogue *)
  in
  let com300_code = Result.get_ok (Code.of_string "COM-300") in
  let m_sel_com300 = { m_hard_before_ma1 with cursor = Some com300_code } in
  let f_sel = Frame.of_model m_sel_com300 in
  let a27 = Result.get_ok (Sem.of_string "A27") in
  let a28 = Result.get_ok (Sem.of_string "A28") in
  check (Frame.selected_fit_at f_sel a27 <> Some Placement.Fit_bad)
    "COM-300 (block c) in BA5 (A27) satisfies hard `block c -> before MA1`";
  check (Frame.selected_fit_at f_sel a28 = Some Placement.Fit_bad)
    "COM-300 (block c) sliding to MA1 (A28) is flagged Fit_bad (red dot!)";
  (* Bidirectional flashing: COM-300 violates recommended-met -> constraints pane flashes & remembers across focus switch *)
  check (Frame.selected_constraint_hits f_sel <> [])
    "selecting COM-300 in catalogue identifies colliding constraints";
  check (Frame.should_pulse f_sel)
    "selecting a course with colliding constraints activates pulse";
  let s_cat = render_str (snd (View.draw m_sel_com300 (170, 52))) in
  check (has_substr s_cat "collides with")
    "constraints toolbar summarizes colliding constraints for selected catalogue course";
  let m_moved_to_c = App.update m_sel_com300 Constraints in
  let f_moved = Frame.of_model m_moved_to_c in
  check (m_moved_to_c.focus = "constraints" && m_moved_to_c.cursor = Some com300_code)
    "moving focus to constraints remembers catalogue cursor (COM-300)";
  check (Frame.selected_constraint_hits f_moved <> [])
    "colliding constraints stay highlighted & flashing after moving focus into constraints";

  (* ── DAG arrows (→CODE, CODE→, →CODE→), prefer override funnel, and multi-course clash boxes ── *)
  let com202_c = Result.get_ok (Code.of_string "COM-202") in
  let cs302_c = Result.get_ok (Code.of_string "CS-302") in
  let nx422_c = Result.get_ok (Code.of_string "NX-422") in
  let ee202b_c = Result.get_ok (Code.of_string "EE-202b") in
  check (snd (Frame.dag_kinds f0 com202_c) = Some Prereq.Required)
    "COM-202 has outgoing required DAG arrow (COM-202→)";
  check (fst (Frame.dag_kinds f0 com300_code) = Some Prereq.Required)
    "COM-300 has incoming required DAG arrow (→COM-300)";
  check (fst (Frame.dag_kinds f0 cs302_c) = Some Prereq.Required)
    "CS-302 has incoming required DAG arrow (→CS-302)";
  check
    (snd (Frame.dag_kinds f0 ee202b_c) = Some Prereq.Recommended
    && fst (Frame.dag_kinds f0 nx422_c) = Some Prereq.Recommended)
    "EE-202b ⇢ NX-422 has recommended DAG arrows";
  let s_dag = render_str (snd (View.draw m_com202 (170, 52))) in
  check (has_substr s_dag "COM-202→" && has_substr s_dag "→COM-300")
    "universal Paint.code renders →CODE / CODE→ arrows everywhere including catalogue";
  check (has_substr s_dag "──→" && has_substr s_dag "┄┄⇢" && has_substr s_dag "max-load 42")
    "planner screen shows visual DAG edges AND visible constraints list";

  (* Prefer override funnel: lecture beats exercises by default, customizable via `prefer ...` *)
  let ex_entry : Week.entry =
    {
      code = com202_c;
      kind = Slot.Exercises;
      slot = { day = Slot.Mon; start = 10; stop = 12; kind = Slot.Exercises };
      counted = true;
    }
  in
  let lec_entry : Week.entry =
    {
      code = cs302_c;
      kind = Slot.Lecture;
      slot = { day = Slot.Mon; start = 10; stop = 12; kind = Slot.Lecture };
      counted = true;
    }
  in
  let resolved_default = Frame.resolve_cell f0 ba4 [ ex_entry; lec_entry ] in
  check ((List.hd resolved_default).kind = Slot.Lecture)
    "default `prefer lecture > lab > exercises` lets lecture override exercises";
  let parsed_pref =
    Filter_format.parse_constraint ~profile:world.profile world.categories
      "prefer exercises > lecture"
  in
  check
    (match parsed_pref with
    | Ok (Plan_constraint.Prefer [ Filter.Slot_kind Slot.Exercises; Filter.Slot_kind Slot.Lecture ])
      -> true
    | _ -> false)
    "infix `prefer exercises > lecture` parses cleanly";

  (* Weeks layout displays ALL clashing courses (no opaque +1 hiding them) *)
  let weeks_str = render_str (snd (View.draw weeks_m (170, 52))) in
  check (not (has_substr weeks_str "+1"))
    "weeks calendar displays all clashing courses instead of hiding behind +1";

  (* EQ-OPT removed from universal sample plan *)
  check
    (not (List.exists (fun x -> Code.to_string (code x) = "EQ-OPT") f0.cs))
    "no synthetic transfer placeholder in default plan";

  (* Switchable marquee course names (`N` toggle): one funnel across DAG, weeks, constraints *)
  check (Canvas.marquee ~width:14 ~tick:0 "Algebra" = "Algebra")
    "short course names do not scroll in marquee";
  let mq0 = Canvas.marquee ~width:12 ~tick:0 "Probabilités et statistique" in
  let mq5 = Canvas.marquee ~width:12 ~tick:5 "Probabilités et statistique" in
  check
    (Canvas.text_width mq0 = 12 && Canvas.text_width mq5 = 12 && mq0 <> mq5)
    "UTF-8 marquee keeps exact fixed column width while scrolling across ticks";
  let m_names = App.update initial Toggle_names in
  check (m_names.show_names && Frame.should_pulse (Frame.of_model m_names))
    "Toggle_names (`N`) enables show_names and activates tick pulsing";
  let s_names0 = render_str (snd (View.draw m_names (170, 52))) in
  let m_names_scrolled =
    List.fold_left (fun acc _ -> App.update acc Tick) m_names [ 1; 2; 3; 4; 5 ]
  in
  let s_names5 = render_str (snd (View.draw m_names_scrolled (170, 52))) in
  check (has_substr s_names0 "Electronique I")
    "with show_names ON, EE-202b displays as Electronique I in the DAG";
  check (s_names0 <> s_names5)
    "marquee course names advance smoothly across Tick events";
  let m_codes_again = App.update m_names Toggle_names in
  check (not m_codes_again.show_names) "pressing N again switches back to course codes";

  print_endline "ui tests passed"
