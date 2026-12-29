open Course

let check ok label = if not ok then failwith ("FAIL: " ^ label)
let world, edits, layouts = Load.folder ~widgets:Widgets.names "../data"
let initial = App.init world edits layouts

let render_plain (w, h) img =
  let buf = Buffer.create (w * h) in
  Notty.Render.to_buffer buf Notty.Cap.dumb (0, 0) (w, h) img;
  Buffer.contents buf

let () =
  (* ── overlay state exclusivity and key resolution ── *)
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
  check (Keys.resolve m (`ASCII '?', []) = Some (Msg Toggle_help)) "? opens help";
  check (Keys.resolve m (`ASCII 'c', []) = Some (Msg Constraints)) "c opens constraints";
  check (Keys.resolve help (`Escape, []) = Some (Msg Close_overlay)) "Esc closes help";
  check (Keys.resolve help (`ASCII '?', []) = Some (Msg Close_overlay)) "? closes help";
  check (Keys.resolve constr (`Escape, []) = Some (Msg Close_overlay)) "Esc closes constraints";
  check (Keys.resolve constr (`Arrow `Down, []) = Some (Msg Down)) "Down works inside constraints";
  check (Keys.resolve constr (`Arrow `Right, []) = Some (Msg Right)) "Right slides inside constraints";
  check (Keys.resolve filt (`Escape, []) = Some (Msg Filter_cancel)) "Esc cancels filter";
  check (Keys.resolve filt (`Enter, []) = Some (Msg Filter_apply)) "Enter applies filter";

  (* ── unified Paint.code_attr invariants ── *)
  let f = Frame.of_model m in
  let sel = Option.get f.selected in
  let sel_attr = Paint.code_attr f (code sel) in
  check (sel_attr <> Theme.plain) "selected course is highlighted";
  (match f.neighbours with
  | n :: _ ->
      let n_attr = Paint.code_attr f n in
      let n_on_popup = Paint.code_attr ~back:Theme.popup_bg f n in
      check (n_attr <> Theme.plain) "neighbour is highlighted";
      check (n_on_popup <> n_attr) "surface background composes into code_attr"
  | [] -> ());

  (* ── pure domain projections: Tracks & Week.clash_spans ── *)
  let t_plan = Tracks.of_plan world.prereqs f.idx f.cs in
  check (t_plan.tracks <> []) "tracks computed from plan";
  let ba3 = Result.get_ok (Sem.of_string "A26") in
  let spans = Week.clash_spans (Week.of_semester f.cs ba3) in
  check (List.for_all (fun (s : Week.clash_span) -> s.stop > s.start) spans) "valid clash spans";

  (* ── rendering invariants: every layout × overlay × screen size fits exact (w, h) ── *)
  let weeks_m = App.update m Next_layout in
  let moved_m = App.update m Right in
  let states =
    [
      ("planner", m);
      ("planner-moved", moved_m);
      ("weeks", weeks_m);
      ("constraints", App.update m Constraints);
      ("constraints-moved", App.update moved_m Constraints);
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
      dump "planner" (132, 30) m;
      dump "weeks" (132, 30) weeks_m;
      dump "constraints" (132, 30) (App.update m Constraints);
      dump "help" (132, 30) (App.update m Toggle_help);
      dump "filter" (132, 30) (App.update m Filter_start);
      dump "narrow-80x24" (80, 24) moved_m
  | _ -> ());

  print_endline "ui tests passed"
