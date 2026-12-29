open Course

let check ok label = if not ok then failwith ("FAIL: " ^ label)
let world, edits, layouts = Load.folder ~widgets:Widgets.names "../data"
let initial = App.init world edits layouts

let render_plain (w, h) img =
  let buf = Buffer.create (w * h) in
  Notty.Render.to_buffer buf Notty.Cap.dumb (0, 0) (w, h) img;
  Buffer.contents buf

let () =
  (* ── single source of truth for widget names ── *)
  check (Widgets.names = Layout_spec.default_widgets) "Widgets.names matches Layout_spec.default_widgets";

  (* ── overlay state exclusivity and F1 / ? / c key resolution ── *)
  let m = initial in
  check (m.overlay = None) "starts with no overlay";
  let help = App.update m Toggle_help in
  check (help.overlay = Some Help) "opens help";
  check ((App.update help Toggle_help).overlay = None) "toggles help off";
  check ((App.update help Close_overlay).overlay = None) "close_overlay closes help";
  let constr = App.update help Constraints in
  check (constr.overlay = Some Constraints) "switches help to constraints";
  check ((App.update constr Constraints).overlay = None) "toggles constraints off";
  check ((App.update constr Close_overlay).overlay = None) "close_overlay closes constraints";
  let filt = App.update constr Filter_start in
  check (Option.is_some (App.filter_draft filt)) "switches constraints to filter";
  check ((App.update filt Close_overlay).overlay = None) "close_overlay cancels filter";

  (* ── Keys.resolve consistency across overlay modes ── *)
  check (Keys.resolve m (`Function 1, []) = Some (Msg Toggle_help)) "F1 opens help";
  check (Keys.resolve m (`ASCII '?', []) = Some (Msg Toggle_help)) "? opens help";
  check (Keys.resolve m (`ASCII 'c', []) = Some (Msg Constraints)) "c opens constraints";
  check (Keys.resolve help (`Function 1, []) = Some (Msg Close_overlay)) "F1 closes help";
  check (Keys.resolve help (`Escape, []) = Some (Msg Close_overlay)) "Esc closes help";
  check (Keys.resolve help (`ASCII '?', []) = Some (Msg Close_overlay)) "? closes help";
  check (Keys.resolve constr (`Function 1, []) = Some (Msg Toggle_help)) "F1 opens help from constraints";
  check (Keys.resolve constr (`Escape, []) = Some (Msg Close_overlay)) "Esc closes constraints";
  check (Keys.resolve constr (`Arrow `Down, []) = Some (Msg Down)) "Down works inside constraints";
  check (Keys.resolve constr (`Arrow `Right, []) = Some (Msg Right)) "Right slides inside constraints";
  check (Keys.resolve filt (`Function 1, []) = Some (Msg (Filter_edit Help))) "F1 toggles filter syntax";
  check (Keys.resolve filt (`Escape, []) = Some (Msg Filter_cancel)) "Esc cancels filter";
  check (Keys.resolve filt (`Enter, []) = Some (Msg Filter_apply)) "Enter applies filter";

  (* ── unified Paint.code_attr and Paint.slot_attr invariants ── *)
  let f = Frame.of_model m in
  let sel = Option.get f.selected in
  let sel_attr = Paint.code_attr f (code sel) in
  check (sel_attr <> Theme.plain) "selected course is highlighted";
  let lec = Paint.slot_attr f { code = code sel; kind = Slot.Lecture; counted = true } in
  let exe = Paint.slot_attr f { code = code sel; kind = Slot.Exercises; counted = true } in
  let lab = Paint.slot_attr f { code = code sel; kind = Slot.Lab; counted = true } in
  check (lec <> exe && exe <> lab && lec <> lab) "slot kinds have distinct colors";
  (match f.neighbours with
  | n :: _ ->
      let n_attr = Paint.code_attr f n in
      let n_on_popup = Paint.code_attr ~back:Theme.popup_bg f n in
      check (n_attr <> Theme.plain) "neighbour is highlighted";
      check (n_on_popup <> n_attr) "surface background composes into code_attr"
  | [] -> ());

  (* ── formal constraints engine invariants ── *)
  let c_items = Constraint.course_constraints world f.idx f.cs sel in
  let p_items = Constraint.plan_constraints world f.cs f.projection f.problems in
  check (List.length c_items >= 2) "course constraints extracted";
  check (List.length p_items = 4) "plan constraints extracted";

  (* ── pure domain projections: Tracks & Week.clash_spans ── *)
  let t_plan = Tracks.of_plan world.prereqs f.idx f.cs in
  check (t_plan.tracks <> []) "tracks computed from plan";
  let ba3 = Result.get_ok (Sem.of_string "A26") in
  let spans = Week.clash_spans (Week.of_semester f.cs ba3) in
  check (List.for_all (fun (s : Week.clash_span) -> s.stop > s.start) spans) "valid clash spans";

  (* ── rendering invariants: every layout × overlay × screen size fits exact (w, h) ── *)
  let weeks_m = App.update m Next_layout in
  let moved_m = App.update m Right in
  let cs457 = { m with cursor = Some (Result.get_ok (Code.of_string "CS-457")) } in
  let states =
    [
      ("planner", m);
      ("planner-moved", moved_m);
      ("weeks", weeks_m);
      ("constraints", App.update m Constraints);
      ("constraints-cs457", App.update cs457 Constraints);
      ("help", App.update m Toggle_help);
      ("filter", App.update m Filter_start);
      ("filter-help", App.update (App.update m Filter_start) (Filter_edit Help));
      ("quitting", { moved_m with quitting = true });
    ]
  in
  let sizes = [ (160, 45); (132, 38); (80, 24); (40, 12); (24, 7) ] in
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

  (* ── optional visual snapshot dump when PREVIEW=1 ── *)
  (match Sys.getenv_opt "PREVIEW" with
  | Some "1" ->
      let dump title size st =
        let _, img = View.draw st size in
        Printf.printf "\n=== %s (%dx%d) ===\n%s\n" title (fst size) (snd size)
          (render_plain size img)
      in
      dump "planner" (156, 40) m;
      dump "constraints-cs457" (156, 40) (App.update cs457 Constraints);
      dump "constraints-com300" (156, 40) (App.update m Constraints);
      dump "weeks" (156, 36) weeks_m;
      dump "help" (132, 30) (App.update m Toggle_help)
  | _ -> ());

  print_endline "ui tests passed"
