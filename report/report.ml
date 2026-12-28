(* The text report.   dune exec report -- [sem | rules | check | bench | all | a28 | s27 ...] *)
open Course
open Table

let plan = Edit.replay Data.courses Edits.edits

(* ── pieces ── *)
let status_cell x =
  match x.status with
  | Done -> cell ~tone:Dim "done"
  | Jan -> cell "Jan"
  | In -> cell ""
  | Maybe -> cell ~tone:Dim "maybe"
  | Check _ -> cell ~tone:Warn "check"

let course_row ?(note = cell "") x =
  [
    status_cell x;
    cell x.code;
    cell x.name;
    cell ~right:true (string_of_int x.ects);
    cell ~tone:Dim (bucket_name x.bucket);
    note;
  ]

let issue_cell = function
  | None -> cell ""
  | Some ((Not_given | Too_early) as i) -> cell ~tone:Bad (issue_text i)
  | Some i -> cell ~tone:Warn (issue_text i)

let split_note t =
  match Plan.split plan t with
  | ba, ma when ba > 0 && ma > 0 -> Printf.sprintf "%d bachelor + %d master" ba ma
  | _ -> ""

(* ── views ── *)
let overview () =
  title "Plan";
  print
    (Sem.span
    |> List.map (fun t ->
        [
          cell (Sem.label t);
          cell ~right:true (string_of_int (Plan.sem_ects plan t));
          cell ~tone:Dim (split_note t);
        ]));
  let failing = Rules.failing plan in
  title "Status";
  print
    [
      [
        cell "rules";
        (if failing = [] then
           cell ~tone:Good (Printf.sprintf "all %d ok" (List.length Rules.all))
         else cell ~tone:Bad (Printf.sprintf "%d failing" (List.length failing)));
      ];
      [
        cell "to check"; cell ~tone:Warn (string_of_int (List.length (Plan.checks plan)));
      ];
      [ cell "bench"; cell (string_of_int (List.length (Plan.on_bench plan))) ];
    ]

let semester t =
  let note = split_note t in
  title
    (Printf.sprintf "%s   %d ECTS%s" (Sem.label t) (Plan.sem_ects plan t)
       (if note = "" then "" else "  (" ^ note ^ ")"));
  print
    (List.map (fun x -> course_row ~note:(issue_cell (issue x t)) x) (Plan.in_sem plan t))

let rules () =
  let section name rs =
    title name;
    print
      (rs
      |> List.map (fun (r : Rules.t) ->
          [
            cell r.what;
            cell ~right:true ((if r.at_most then "<= " else "") ^ string_of_int r.need);
            cell ~right:true (string_of_int (r.have plan));
            (if Rules.ok plan r then cell ~tone:Good "ok" else cell ~tone:Bad "FAIL");
          ]))
  in
  section "Bachelor" Rules.bachelor;
  section "Master" Rules.master

let check () =
  title "To check";
  let notes =
    Plan.checks plan
    |> List.filter_map (fun x ->
        match x.status with
        | Check why -> Some [ cell x.code; cell ~tone:Warn why ]
        | _ -> None)
  in
  let questions =
    List.map (fun (k, v) -> [ cell k; cell ~tone:Warn v ]) Data.open_questions
  in
  print (notes @ questions)

let bench () =
  title "Bench   (could go in)";
  let fits x =
    Sem.future
    |> List.filter (possible x)
    |> List.map (fun t -> Sem.short t ^ if x.offer t = Offer.Unsure then "?" else "")
    |> String.concat " "
  in
  print (List.map (fun x -> course_row ~note:(cell (fits x)) x) (Plan.on_bench plan))

(* ── command line ── *)
let parse_sem str =
  try
    Scanf.sscanf (String.lowercase_ascii str) "%c%2d%!" (fun c yy ->
        match c with
        | 'a' -> Some (Sem.a (2000 + yy))
        | 's' -> Some (Sem.s (2000 + yy))
        | _ -> None)
  with _ -> None

let usage () =
  print_endline
    "\n  report [sem | rules | check | bench | all | a28 | s27 ...]    tui to edit"

let () =
  (match List.tl (Array.to_list Sys.argv) with
  | [] ->
      overview ();
      usage ()
  | [ "sem" ] -> List.iter semester Sem.span
  | [ "rules" ] -> rules ()
  | [ "check" ] -> check ()
  | [ "bench" ] -> bench ()
  | [ "all" ] ->
      List.iter semester Sem.span;
      rules ();
      check ();
      bench ()
  | [ arg ] -> (
      match parse_sem arg with
      | Some t -> semester t
      | None -> usage ())
  | _ -> usage ());
  print_newline ()
