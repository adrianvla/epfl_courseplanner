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
  check (Category.name (find_course (App.courses initial) "COM-202").counts.id = "ba/block/a")
    "COM-202 is ba/block/a in SC";
  let picker = App.update initial Program_open in
  let switched = App.update picker (Program_cycle 1) in
  check ((App.state switched).program.bachelor = "IN") "cycled bachelor section to IN";
  check (Category.name (find_course (App.courses switched) "COM-202").counts.id = "ba/option")
    "COM-202 becomes ba/option in IN";
  check (Category.name (find_course (App.courses switched) "CS-214").counts.id = "ba/block/a")
    "CS-214 becomes ba/block/a in IN";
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
  let cap36 = App.update (type_rule cleared_cap "(max-load 36cr)") Rule_editor_apply in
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

  (* 5b. Wildcard degree rule (row 7 = BA · Block avg) is filterable with f -> ba/block/* *)
  let at_block_avg = App.update (App.update at_rec Rule_down) Rule_down in
  let filt_ba = App.update at_block_avg Rule_filter_violators in
  check (filt_ba.focus = "catalogue" && filt_ba.filter.source = "ba/block/*")
    "f on wildcard degree rule BA · Block avg filters catalogue to ba/block/*";

  (* ── orthogonal expression language: block/core, start/end De Morgan duality, before/after ── *)
  let parse = Filter_format.parse ~profile:world.profile world.categories in
  check (parse "(block a)" = parse "(is block-a)") "(block a) maps cleanly to block-a";
  check (parse "(core cg)" = parse "(is core-cg)") "(core cg) maps cleanly to core-cg";
  let f0 = Frame.of_model initial in
  let start_ge9 = Result.get_ok (parse "(start >= 9h)") in
  let not_start_lt9 = Result.get_ok (parse "(not (start < 9h))") in
  let end_le18 = Result.get_ok (parse "(end <= 18h)") in
  let not_end_gt18 = Result.get_ok (parse "(not (end > 18h))") in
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
  let bw, bh = View.body (215, 52) in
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
        (Printf.sprintf "calendar gets full 1-hour height at 215x52 (got %d, want >= %d)" ch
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
  let _, img_tall = View.draw initial (215, 52) in
  let buf2 = Buffer.create 8192 in
  Notty.Render.to_buffer buf2 Notty.Cap.dumb (0, 0) (215, 52) img_tall;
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
        (Printf.sprintf "full 1-hour calendar at 215x52 shows hour %d" hr))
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
    let m2 = type_rule m1 "(start >= 9h)" in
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
         "(implies (day fri) (end <= 12h))")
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
         "(every-slot (any (slot exercises) (start >= 10h)))")
  in
  let no_early_implies =
    Result.get_ok
      (Filter_format.parse ~profile:world.profile world.categories
         "(every-slot (implies (any (slot lab) (slot lecture)) (start >= 10h)))")
  in
  let no_early_dual =
    Result.get_ok
      (Filter_format.parse ~profile:world.profile world.categories
         "(not (any-slot (all (any (slot lab) (slot lecture)) (start < 10h))))")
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
  let infix_ex_or_10 = Result.get_ok (parse "exercises or start >= 10h") in
  let infix_impl = Result.get_ok (parse "(lab or lecture) -> start >= 10h") in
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
    (Filter_format.parse_constraint ~profile:world.profile world.categories "max-load 36cr"
    = Ok (Plan_constraint.Max_load 36))
    "infix `max-load 36` parses cleanly";

  (* ── standard timeline includes BA1..MA4 and interactive `T` editor merges/splits live ── *)
  let future_tags = List.map (Profile.tag f0.p) (Profile.future f0.p) in
  check (List.mem "MA1" future_tags && List.mem "BA6" future_tags)
    "default timeline has both BA6 and MA1 (not user-specific overlap)";
  let tl_open = App.update initial Timeline_open in
  (* cursor 0 = BA1, 1 = BA2, 2 = BA3, 3 = BA4, 4 = BA5, 5 = BA6 -> press `m` to merge MA1 into BA6 *)
  let step_n n m = List.fold_left (fun acc _ -> App.update acc (Timeline_step 1)) m (List.init n Fun.id) in
  let at_ba6 = step_n 5 tl_open in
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

  (* ── BA1 & BA2 first-class support + Euler accelerated BA1+BA3 / BA2+BA4 merges ── *)
  let span_tags = List.map (Profile.tag f0.p) (Profile.span f0.p) in
  check (List.hd span_tags = "BA1" && List.mem "BA2" span_tags)
    "BA1 and BA2 are always present in the full timeline span";
  let plan_from_ba1 = App.update tl_open Timeline_set_start in
  let f_ba1 = Frame.of_model plan_from_ba1 in
  check (List.hd (List.map (Profile.tag f_ba1.p) (Profile.future f_ba1.p)) = "BA1")
    "pressing p on BA1 in T editor makes BA1 plannable";
  let euler =
    plan_from_ba1
    |> (fun m -> App.update m (Timeline_merge true)) (* BA1 + BA3 *)
    |> (fun m -> App.update m (Timeline_step 1)) (* move to BA2 *)
    |> fun m -> App.update m (Timeline_merge true) (* BA2 + BA4 *)
  in
  let f_euler = Frame.of_model euler in
  let euler_tags = List.map (Profile.tag f_euler.p) (Profile.span f_euler.p) in
  check
    (List.hd euler_tags = "BA1/BA3"
    && List.nth euler_tags 1 = "BA2/BA4"
    && List.nth euler_tags 2 = "BA5")
    "Euler BA1+BA3 & BA2+BA4 merges collapse the emptied year while preserving Autumn/Spring";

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
  check (has_substr s_dag "──→" && has_substr s_dag "┄┄⇢" && has_substr s_dag "max-load 42cr")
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
  let s_dag_names = render_str (Dag_view.widget (Frame.of_model m_names) 100 30) in
  check
    (has_substr s_dag_names "Electronique I"
    && has_substr s_dag_names "Signal process"
    && has_substr s_names0 "Introduction")
    "with show_names ON, course codes display as marquee course names in the DAG";
  check (s_names0 <> s_names5)
    "marquee course names advance smoothly across Tick events";
  let m_codes_again = App.update m_names Toggle_names in
  check (not m_codes_again.show_names) "pressing N again switches back to course codes";

  (* ── Scraped BA1/BA2 propédeutique data, tree wildcards, grades, compensation, `G` popup, `[ ]` BA1 shift ── *)
  let has_proped =
    List.exists
      (fun x -> Category.matches_pattern "ba/proped/*" x.counts.id && ects x > 0)
      f0.cs
  in
  check has_proped "real BA1/BA2 propédeutique courses scraped with non-zero coefficients";
  check (not (has_substr (render_str (snd (View.draw initial (170, 52)))) "Jan "))
    "cryptic Jan status removed in favor of tkn / grades";
  check (has_substr (render_str (snd (View.draw initial (170, 52)))) "Rate")
    "catalogue column renamed from Pri to Rate";

  (* Wildcard measure-comparison constraints: `avg ba/block/* >= 4.0` and `ects * >= target` *)
  check
    (Result.is_ok
       (Filter_format.parse_constraint ~profile:world.profile world.categories
          "avg (ba/block/*) >= 4.0"))
    "wildcard average constraint parses cleanly";
  check
    (Result.is_ok
       (Filter_format.parse_constraint ~profile:world.profile world.categories
          "ects (*) >= target"))
    "self-targeting wildcard ECTS constraint parses cleanly";
  check
    (Result.is_ok
       (Filter_format.parse_constraint ~profile:world.profile world.categories
          "ects (BA and sem >= MA1) <= 10cr"))
    "composed pure measure constraint `ects (BA and sem >= MA1) <= 10cr` parses cleanly";

  (* Grade popup `G` + EPFL block compensation + failed uncompensated retake recording *)
  let type_grade m s =
    let m = App.update m Grade_open in
    let m = App.update m (Grade_edit_action Clear) in
    let m =
      String.fold_left
        (fun acc c -> App.update acc (Grade_edit_action (Insert (Uchar.of_char c))))
        m s
    in
    App.update m Grade_apply
  in
  (* Give CS-250 (ba/block/a, 8 ECTS) 5.0 and MATH-203d (ba/block/a, 6 ECTS) 3.5 -> avg = (40+21)/14 = 4.36 >= 4.0 -> compensated! *)
  let m_comp = type_grade (type_grade initial "Algorithms I 5.0") "MATH-203d 3.5" in
  let f_comp = Frame.of_model m_comp in
  let math203 = find_course f_comp.cs "MATH-203d" in
  check (Grade.outcome f_comp.st.grades f_comp.cs math203 = Grade.Compensated)
    "3.5 in ba/block/a is compensated when block avg >= 4.0";
  check (Grade.earns_ects f_comp.st.grades f_comp.cs math203)
    "compensated course still earns its ECTS";

  (* Give EE-202b (ba/option, uncompensated, Took A26) 3.0 -> Failed (0 ECTS); Space records attempt and retakes! *)
  let m_fail = type_grade initial "Electronique I 3.0" in
  let f_fail = Frame.of_model m_fail in
  let ee202 = find_course f_fail.cs "EE-202b" in
  check (Grade.outcome f_fail.st.grades f_fail.cs ee202 = Grade.Failed)
    "3.0 in uncompensated ba/option fails";
  check (not (Grade.earns_ects f_fail.st.grades f_fail.cs ee202))
    "failed uncompensated course earns 0 ECTS";
  let m_retake = App.update { m_fail with cursor = Some (code ee202) } Cycle in
  let f_retake = Frame.of_model m_retake in
  check (Code.Map.mem (code ee202) f_retake.st.attempts)
    "retaking a failed course records the previous attempt in history";
  check (chosen (find_course f_retake.cs "EE-202b"))
    "retaken course is re-scheduled as Want in future";

  (* Shifting BA1 start year (`[` / `]` in T editor) *)
  let tl_ba1_shifted =
    App.update (App.update initial Timeline_open) (Timeline_shift_bachelor (-2))
  in
  check
    (Sem.index (Frame.of_model tl_ba1_shifted).p.bachelor_start
    = Sem.index f0.p.bachelor_start - 2)
    "`[` in T editor shifts BA1 start earlier by 1 year";

  (* ── Equivalences & Transfers (`E` overlay): section-change / first-year equivalence ── *)
  let drop_proped =
    let pairs =
      f0.cs
      |> List.filter (fun x -> Category.matches_pattern "ba/proped/*" x.counts.id)
      |> List.map (fun x -> (code x, Out))
    in
    App.reconcile { initial with edits = initial.edits @ [ Edit.Batch pairs ] }
  in
  let type_equiv m s =
    let m = App.update m Equiv_open in
    let m =
      String.fold_left
        (fun acc c -> App.update acc (Equiv_edit_action (Insert (Uchar.of_char c))))
        m s
    in
    App.update m Equiv_apply
  in
  let m_eq =
    type_equiv drop_proped "EQ-PROPED BA2 60 4.83 ba/proped/* First-year equivalence"
  in
  let f_eq = Frame.of_model m_eq in
  let eq_proped = find_course f_eq.cs "EQ-PROPED" in
  check
    (ects eq_proped = 60
    && Code.Map.find_opt (code eq_proped) f_eq.grades = Some (Grade.Gpa 4.83))
    "EQ-PROPED equivalence injects 60 ECTS and exact unrounded 4.83 GPA (never snapped to 4.75)";
  let prereqs_ev =
    List.find (fun (ev : Plan_constraint.eval) -> ev.rule.spec = Prereqs_met) f_eq.constraints
  in
  check (prereqs_ev.status = Satisfied)
    "EQ-PROPED (satisfies ba/proped/*) satisfies all BA1/BA2 prerequisites without propédeutique courses";
  let proped_avg_ev =
    List.find
      (fun (ev : Plan_constraint.eval) ->
        match ev.rule.spec with
        | Degree_rule (Rules.Avg { filter = Filter.Cat "ba/proped/*"; _ }) -> true
        | _ -> false)
      f_eq.constraints
  in
  check (proped_avg_ev.status = Satisfied && has_substr proped_avg_ev.detail "4.83")
    "BA · Proped avg preserves exact forwarded equivalence GPA (4.83/4.00)";
  let saved_text = Write.edits world.initial m_eq.edits in
  check (has_substr saved_text "(equiv (code EQ-PROPED)" && has_substr saved_text "(gpa 4.83)")
    "equivalence persists exact unrounded (gpa 4.83) cleanly to edits.sexp";

  (* ── one-line editors open on what is there: render and parse are inverses ── *)
  let ctx_eq = (f_eq.p, world.categories, f_eq.cs) in
  List.iter
    (fun (e : Equiv.t) ->
      check (Line_codec.round_trips Equiv_ops.codec ctx_eq e)
        ("equivalence line round-trips: " ^ Equiv_ops.render e))
    (App.state m_eq).equivs;
  let odd = { (List.hd (App.state m_eq).equivs) with gpa = Some 4.837; code = Result.get_ok (Code.of_string "EQ-ODD") } in
  check (Line_codec.round_trips Equiv_ops.codec ctx_eq odd)
    "a GPA with 3 decimals survives the line (no snapping to 2 decimals)";
  let ungraded = { odd with gpa = None } in
  check (Line_codec.round_trips Equiv_ops.codec ctx_eq ungraded) "an ungraded equivalence round-trips";
  let graded =
    List.filter_map
      (fun x -> Option.map (fun g -> (code x, Some g)) (Code.Map.find_opt (code x) f_eq.grades))
      f_eq.cs
  in
  let equiv_codes = List.map (fun (e : Equiv.t) -> e.code) (App.state m_eq).equivs in
  List.iter
    (fun cg ->
      check (Line_codec.round_trips Grade_ops.codec (equiv_codes, f_eq.cs) cg)
        ("grade line round-trips: " ^ Grade_ops.render cg))
    graded;

  (* place: New appends, At i replaces in place, [same] drops the entry it collides with *)
  check (Line_codec.place New [ 1; 2 ] 3 = ([ 1; 2; 3 ], 2)) "place New appends";
  check (Line_codec.place (At 0) [ 1; 2 ] 9 = ([ 9; 2 ], 0)) "place At replaces in place";
  check (Line_codec.place ~same:( = ) (At 1) [ 1; 2; 3 ] 1 = ([ 1; 3 ], 0))
    "place At drops the other element with the same key";

  (* e on a selected equivalence opens its line; changing the GPA edits it in place *)
  let opened = App.update (App.update { m_eq with overlay = None } Equiv_open) Equiv_edit_selected in
  (match opened.overlay with
  | Some (Equiv_edit { editing = Some (At 0, ed); _ }) ->
      check (ed.text = Equiv_ops.render (List.hd (App.state m_eq).equivs))
        "e prefills the selected equivalence's line"
  | _ -> check false "e opens the editor on the selected equivalence");
  let retyped =
    String.fold_left
      (fun acc c -> App.update acc (Equiv_edit_action (Insert (Uchar.of_char c))))
      (App.update opened (Equiv_edit_action Clear))
      "EQ-PROPED S26 60 5.10 ba/proped/* First-year equivalence"
  in
  let edited = App.update retyped Equiv_apply in
  (match (App.state edited).equivs with
  | [ e ] -> check (e.gpa = Some 5.10) "editing changes the GPA of the same entry"
  | _ -> check false "editing keeps exactly one equivalence");
  check (List.length edited.edits = List.length m_eq.edits + 1) "an edit is one undoable step";
  let unchanged = App.update opened Equiv_apply in
  check (List.length unchanged.edits = List.length m_eq.edits)
    "saving an unchanged line records no edit";

  (* G on a graded course opens on its grade *)
  (match graded with
  | (c, _) :: _ ->
      let on_c = App.reconcile { m_eq with cursor = Some c } in
      (match (App.update on_c Grade_open).overlay with
      | Some (Grade_edit ed) ->
          check (ed.text = Grade_ops.render (c, Code.Map.find_opt c f_eq.grades))
            "G prefills the current grade"
      | _ -> check false "G opens the grade editor")
  | [] -> ());

  (* Strictly typed unit-safe DSL rejects untyped numbers & unit mismatches *)
  List.iter
    (fun (bad, msg) ->
      check
        (Result.is_error
           (Filter_format.parse_constraint ~profile:world.profile world.categories bad))
        msg)
    [
      ("ects (ba/block/a) >= 22.5cr", "rejects fractional credits 22.5cr");
      ("ects (ba/block/a) >= 22", "rejects untyped credits bound 22 (missing cr)");
      ("ects (ba/block/a) >= 22h", "rejects time unit 22h on ects measure");
      ("avg (ba/block/*) >= target", "rejects target bound on avg measure");
      ("avg (ba/block/*) >= 4h", "rejects time unit 4h on avg measure");
      ("distinct (ma/core/*) >= 4cr", "rejects credits unit 4cr on distinct count");
      ("max-load 42", "rejects untyped max-load 42 (missing cr)");
      ("max-load 42h", "rejects time unit 42h on max-load");
      ("start >= 13", "rejects untyped time 13 (missing h)");
      ("start >= 13cr", "rejects credits unit 13cr on start time");
    ];
  check
    (Result.is_ok
       (Filter_format.parse_constraint ~profile:world.profile world.categories "start >= 13:00"))
    "accepts clock notation 13:00 as Time";
  (* Dynamic Stage_target: `sem >= MA1` follows timeline MA1 shifts live *)
  let sem_ge_ma1 = Result.get_ok (parse "sem >= MA1") in
  let tl_early_ma = App.update (App.update initial Timeline_open) (Timeline_shift_master (-1)) in
  let f_early = Frame.of_model tl_early_ma in
  let com302_0 = find_course f0.cs "COM-302" in
  let com302_e = find_course f_early.cs "COM-302" in
  check
    ((not (Filter.matches ~idx:f0.idx f0.p sem_ge_ma1 com302_0))
    && Filter.matches ~idx:f_early.idx f_early.p sem_ge_ma1 com302_e)
    "dynamic Stage_target `sem >= MA1` tracks live MA1 shifts without needing in-master";

  (* Chronological equivalence check: an equivalence in BA5 does NOT satisfy a BA4 prereq *)
  let m_late_eq =
    type_equiv drop_proped "EXCH-LATE BA5 30 5.0 ba/proped/* Late exchange"
  in
  let f_late = Frame.of_model m_late_eq in
  let prereqs_late =
    List.find (fun (ev : Plan_constraint.eval) -> ev.rule.spec = Prereqs_met)
      f_late.constraints
  in
  check (prereqs_late.status = Violated)
    "BA5 equivalence does NOT falsely satisfy BA3/BA4 prerequisites (chronological check)";

  (* ── Universal "where it counts" funnel switcher (`C`) & `hors-plan` ── *)
  let hp_idx =
    world.categories
    |> List.mapi (fun i (c : Category.t) -> (i + 1, c))
    |> List.find (fun (_, (c : Category.t)) -> Category.name c.id = "hors-plan")
    |> fst
  in
  let ee_code = code (find_course f0.cs "EE-202b") in
  let m_c_open = App.update { initial with cursor = Some ee_code } Counts_open in
  let s_c_overlay = render_str (snd (View.draw m_c_open (170, 52))) in
  check
    (has_substr s_c_overlay "Where Course Counts" && has_substr s_c_overlay "hors-plan")
    "C opens Counts_picker overlay listing hors-plan";
  let cur_idx =
    match m_c_open.overlay with
    | Some (Counts_picker i) -> i
    | _ -> failwith "expected Counts_picker"
  in
  let m_to_hp = App.update (App.update m_c_open (Counts_step (hp_idx - cur_idx))) Counts_apply in
  let f_hp = Frame.of_model m_to_hp in
  let ee_hp = find_course f_hp.cs "EE-202b" in
  check (Category.name ee_hp.counts.id = "hors-plan" && ee_hp.counts.level = Category.Extra)
    "C switches EE-202b to hors-plan (Category.Extra)";
  check (not (Grade.earns_ects f_hp.grades f_hp.cs ee_hp))
    "hors-plan course earns 0 degree ECTS";
  let f_hp_filter = Result.get_ok (parse "hors-plan") in
  let f_ba_filter = Result.get_ok (parse "BA") in
  check (Filter.matches ~idx:f_hp.idx f_hp.p f_hp_filter ee_hp)
    "filter `hors-plan` matches hors-plan course";
  check (not (Filter.matches ~idx:f_hp.idx f_hp.p f_ba_filter ee_hp))
    "filter `BA` excludes hors-plan course";
  let m_hp_low_grade = type_grade m_to_hp "EE-202b 2.0" in
  let f_hp_low = Frame.of_model m_hp_low_grade in
  check (Check.of_course f_hp_low.problems ee_code = [])
    "low grade on hors-plan course does not raise a degree problem";
  let saved_counts = Write.edits world.initial m_to_hp.edits in
  check (has_substr saved_counts "(counts EE-202b hors-plan)")
    "category override persists as (counts EE-202b hors-plan) in edits.sexp";
  let m_c_back = App.update { m_to_hp with cursor = Some ee_code } Counts_open in
  let m_auto =
    App.update (App.update m_c_back (Counts_step (-hp_idx))) Counts_apply
  in
  let ee_auto = find_course (App.courses m_auto) "EE-202b" in
  check (Category.name ee_auto.counts.id = "ba/option")
    "selecting auto in Counts_picker restores default study-plan category";

  (* ── Pure `no-clash`: detects clashes on EVERY semester (including BA3 = now),
        with filtering left to explicit predicates like `no-clash (not taken)` ── *)
  let ba3 = Result.get_ok (Sem.of_string "A26") in
  let ba3_spans = Frame.sem_clash_spans f0 ba3 in
  let has_span day start stop c1 c2 =
    List.exists
      (fun (sp : Week.clash_span) ->
        sp.day = day && sp.start = start && sp.stop = stop
        && List.exists (fun c -> Code.to_string c = c1) sp.codes
        && List.exists (fun c -> Code.to_string c = c2) sp.codes)
      ba3_spans
  in
  check
    (has_span Slot.Wed 14 15 "COM-309" "CS-200"
    && has_span Slot.Wed 15 16 "COM-309" "CS-214"
    && has_span Slot.Thu 15 16 "COM-309" "MATH-203d")
    "pure no-clash detects all 3 BA3 clashes (COM-309 vs CS-200, CS-214, MATH-203d)";
  let m_no_taken_clash =
    let m1 = App.update (App.update initial Constraints) Rule_down in
    let m2 = App.update (App.update m1 Rule_edit) (Rule_editor_action Clear) in
    App.update (type_rule m2 "no-clash (not taken)") Rule_editor_apply
  in
  check (Frame.sem_clash_spans (Frame.of_model m_no_taken_clash) ba3 = [])
    "scoping with `no-clash (not taken)` composes cleanly to ignore taken semesters";

  (* ── Course notes (`n`): several lines, Esc keeps them, persist, clear, preview ── *)
  let type_note m text =
    String.fold_left
      (fun acc c ->
        App.update acc
          (Note_edit_action (if c = '\n' then Newline else Edit (Insert (Uchar.of_char c)))))
      m text
  in
  let m_n0 = App.update { initial with cursor = Some ee_code } Note_open in
  let m_n_typed = type_note m_n0 "check lab room\nprof: Burg, labs on Fridays" in
  let s_note_popup = render_str (snd (View.draw m_n_typed (170, 52))) in
  check
    (has_substr s_note_popup "Notes" && has_substr s_note_popup "check lab room"
    && has_substr s_note_popup "labs on Fridays")
    "n opens the notes editor showing every line";
  let m_noted = App.update m_n_typed Note_apply in
  let f_noted = Frame.of_model m_noted in
  check
    (Code.Map.find_opt ee_code f_noted.st.notes = Some "check lab room\nprof: Burg, labs on Fridays")
    "Esc keeps a multi-line note in Edit.state";
  check (m_noted.overlay = None) "the editor closes back to the course list";
  let written = Write.edits world.initial m_noted.edits in
  check (has_substr written "(note EE-202b") "note persists to edits.sexp";
  check
    (match Parsexp.Many.parse_string written with
    | Ok forms ->
        List.exists
          (function
            | Sexplib0.Sexp.List [ Atom "note"; Atom "EE-202b"; Atom text ] ->
                text = "check lab room\nprof: Burg, labs on Fridays"
            | _ -> false)
          forms
    | Error _ -> false)
    "a multi-line note round-trips through edits.sexp";
  check
    (Note_text.summary "check lab room\nprof: Burg\n\nmore" = "check lab room (+2 lines)")
    "one-line places show the first line and how much more there is";
  let m_same = App.update (App.update m_noted Note_open) Note_apply in
  check (List.length m_same.edits = List.length m_noted.edits) "closing an unchanged note records no edit";
  let m_cleared =
    let m1 = App.update m_noted Note_open in
    let m2 = App.update m1 (Note_edit_action (Edit Clear)) in
    App.update m2 Note_apply
  in
  check (Code.Map.find_opt ee_code (App.state m_cleared).notes = None)
    "clearing the notes removes them";
  (* from the preview: n edits, Esc goes back to the preview, which shows the notes *)
  let m_info = App.update { m_noted with overlay = None } Info_open in
  let m_info_n = App.update m_info Note_open in
  let m_back = App.update (type_note m_info_n "\nok") Note_apply in
  check (match m_back.overlay with Some (Info _) -> true | _ -> false) "notes opened from the preview return to it";
  let s_info = render_str (snd (View.draw m_back (170, 52))) in
  check (has_substr s_info "Your notes" && has_substr s_info "labs on Fridays") "the preview shows your notes";

  (* ── Text_area: moves across lines keep the column ── *)
  let ta = Text_input.of_string "abcdef\nxy\nlonger line" in
  let ta = { ta with caret = 4 } in
  let down = Text_area.update ta Down in
  check (down.caret = 9) "Down lands at the column, or the end of a shorter line";
  let down2 = Text_area.update down Down in
  check (down2.caret = 12) "Down again keeps the column it reached";
  check ((Text_area.update down2 Up).caret = 9) "Up moves back a line";
  check ((Text_area.update { ta with caret = 0 } Up).caret = 0) "Up on the first line goes to the start";
  check ((Text_area.update ta Line_end).caret = 6 && (Text_area.update down Line_home).caret = 7)
    "Home/End work within the line";
  let rows = Text_area.rows ~measure:String.length ~width:6 "aaa bbb ccc\n\nz" in
  check (rows = [ (0, 4); (4, 8); (8, 11); (12, 12); (13, 14) ]) "soft wrap breaks after spaces and keeps empty lines";
  check (Text_area.caret_row rows 4 = 1 && Text_area.caret_row rows 12 = 3 && Text_area.caret_row rows 11 = 2)
    "the caret's row follows wraps and line ends";

  (* ── Clean timetable and the printable page ── *)
  let tt = Timetable.of_semester f0.cs s27 in
  check (List.for_all (fun (c : Timetable.course) -> Course.counted (find_course f0.cs (Code.to_string c.c_code))) tt.courses)
    "the clean timetable holds only courses that count (no maybes)";
  check
    (List.for_all
       (fun (a : Timetable.block) ->
         a.lane < a.lanes
         && List.for_all
              (fun (b : Timetable.block) ->
                a == b || a.day <> b.day || not (Timetable.overlaps a b) || a.lane <> b.lane)
              tt.blocks)
       tt.blocks)
    "overlapping meetings never share a lane";
  let html = Timetable_html.render ~title:"BA4 · Spring 2027" tt in
  check (has_substr html "<!DOCTYPE html>" && has_substr html "size: A4 landscape" && has_substr html "ECTS")
    "the printable page is a self-contained A4 landscape document";
  check
    (List.for_all (fun (c : Timetable.course) -> has_substr html (Code.to_string c.c_code)) tt.courses)
    "every counted course is on the page";
  let m_clean = App.update { initial with focus = "week"; week_sem = Some s27 } Week_clean in
  check m_clean.week_clean "p toggles the clean week view";
  let s_clean = render_str (snd (View.draw { m_clean with current = 2 } (200, 50))) in
  check (not (has_substr s_clean "clash")) "the clean view has no clash marks or legend";

  print_endline "ui tests passed"
