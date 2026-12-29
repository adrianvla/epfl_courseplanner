(* The text report.   dune exec report -- [sem | rules | check | prereqs | candidates | all | a28 ...] *)
open Course
open Table

let widgets = Layout_spec.default_widgets

let load dir =
  try Load.folder ~widgets dir
  with Load.Invalid errs ->
    List.iter prerr_endline errs;
    exit 1

let dir =
  match Sys.getenv_opt "COURSE_PLANNING_DATA" with
  | Some d -> d
  | None -> "data"

let w, edits, _ = load dir
let () = List.iter (fun s -> prerr_endline ("note: " ^ s)) w.warnings
let state = Edit.replay w.initial edits
let p = World.effective_profile w state
let plan, projection = World.project w state
let problems = World.problems ~constraints:state.constraints ~profile:p w plan projection
let health = Health.all w.prereqs problems plan
let chosen = List.filter (fun x -> x.choice <> Out) plan

let status_cell x =
  match x.place with
  | Taken (_, Passed) -> cell ~tone:Dim (choice_label x.choice)
  | Taken (_, Pending) -> cell (choice_label x.choice)
  | Taken (_, Failed) -> cell ~tone:Bad (choice_label x.choice)
  | Tentative _ -> cell ~tone:Dim (choice_label x.choice)
  | Planned _ | Candidate -> cell ""

let course_row ?(note = cell "") x =
  [
    status_cell x;
    cell (Code.to_string (code x));
    cell x.info.name;
    cell ~right:true (string_of_int (ects x));
    cell ~tone:Dim (Category.name x.counts.id);
    note;
  ]

(* the first thing worth saying about a course: its worst problem, why it's blocked, its note *)
let note_cell x =
  let worst =
    Check.of_course problems (code x)
    |> List.sort (fun (a : Check.problem) b -> compare a.severity b.severity)
    |> List.map (fun (pr : Check.problem) ->
        cell ~tone:(if pr.severity = Blocking then Bad else Warn) pr.text)
  in
  let blocked =
    let h = Code.Map.find (code x) health in
    Health.explain h
    |> Option.map (cell ~tone:(if h.level = Broken then Bad else Warn))
    |> Option.to_list
  in
  let note =
    Code.Map.find_opt (code x) w.notes |> Option.map (cell ~tone:Warn) |> Option.to_list
  in
  match worst @ blocked @ note with
  | first :: _ -> first
  | [] -> cell ""

let split_note t =
  match Plan.split plan t with
  | ba, ma when ba > 0 && ma > 0 -> Printf.sprintf "%d bachelor + %d master" ba ma
  | _ -> ""

let overview () =
  title "Plan";
  print
    (Profile.span p
    |> List.map (fun t ->
        [
          cell (Profile.label p t);
          cell ~right:true (string_of_int (Plan.sem_ects plan t));
          cell ~tone:Dim (split_note t);
        ]));
  let failing = Rules.failing p w.rules plan in
  title "Status";
  print
    [
      [
        cell "rules";
        (if failing = [] then
           cell ~tone:Good (Printf.sprintf "all %d ok" (List.length w.rules))
         else
           cell ~tone:Bad
             (Printf.sprintf "%d failing: %s" (List.length failing)
                (String.concat ", " (List.map (fun (r : Rules.t) -> r.what) failing))));
      ];
      [
        cell "courses";
        cell
          (Printf.sprintf "%d in the catalogue, %d chosen" (List.length plan)
             (List.length chosen));
      ];
      [
        cell "to check";
        cell ~tone:Warn (string_of_int (List.length (Plan.with_notes w.notes plan)));
      ];
    ]

let semester t =
  let note = split_note t in
  title
    (Printf.sprintf "%s   %d ECTS%s" (Profile.label p t) (Plan.sem_ects plan t)
       (if note = "" then "" else "  (" ^ note ^ ")"));
  print (List.map (fun x -> course_row ~note:(note_cell x) x) (Plan.in_sem plan t))

let rules () =
  Rules.sections w.rules
  |> List.iter (fun section ->
      title section;
      print
        (List.filter (fun (r : Rules.t) -> r.section = section) w.rules
        |> List.map (fun (r : Rules.t) ->
            [
              cell r.what;
              cell ~right:true
                ((match r.bound with
                   | At_most _ -> "<= "
                   | At_least _ -> "")
                ^ string_of_int (Rules.need r));
              cell ~right:true (string_of_int (Rules.have p plan r));
              (if Rules.ok p plan r then cell ~tone:Good "ok" else cell ~tone:Bad "FAIL");
            ])))

let check () =
  title "To check";
  let notes =
    Plan.with_notes w.notes plan
    |> List.map (fun x ->
        [
          cell (Code.to_string (code x)); cell ~tone:Warn (Code.Map.find (code x) w.notes);
        ])
  in
  print (notes @ List.map (fun (k, v) -> [ cell k; cell ~tone:Warn v ]) w.questions)

let prereqs () =
  title "Prerequisites of your chosen courses";
  let idx = Plan.index plan in
  print
    (w.prereqs
    |> List.filter (fun (e : Prereq.edge) ->
        List.exists (fun x -> Code.equal (code x) e.after) chosen)
    |> List.map (fun (e : Prereq.edge) ->
        [
          cell (Code.to_string e.after);
          cell ~tone:Dim (if e.kind = Required then "needs" else "recommends");
          cell (Check.alternatives e);
          cell ~tone:Dim
            (String.concat ", " (List.map (Check.where idx w.assumed) e.before));
          (if Check.met idx w.assumed e then cell ~tone:Good "ok"
           else cell ~tone:(if e.kind = Required then Bad else Warn) "not met");
        ]))

let candidates () =
  title "Candidates   (not chosen; could go in)";
  let fits x = Schedule.window p x |> List.map Sem.to_string |> String.concat " " in
  print
    (List.map
       (fun x -> course_row ~note:(cell (fits x)) x)
       (List.filter (fun x -> x.choice = Out) plan))

let usage () =
  print_endline
    "\n\
    \  report [sem | rules | check | prereqs | candidates | all | a28 | s27 ...]    tui \
     to edit"

let () =
  (match List.tl (Array.to_list Sys.argv) with
  | [] ->
      overview ();
      usage ()
  | [ "sem" ] -> List.iter semester (Profile.span p)
  | [ "rules" ] -> rules ()
  | [ "check" ] -> check ()
  | [ "prereqs" ] -> prereqs ()
  | [ "candidates" ] -> candidates ()
  | [ "all" ] ->
      List.iter semester (Profile.span p);
      rules ();
      check ();
      prereqs ()
  | [ arg ] -> (
      match Sem.of_string (String.uppercase_ascii arg) with
      | Ok t -> semester t
      | Error _ -> usage ())
  | _ -> usage ());
  print_newline ()
