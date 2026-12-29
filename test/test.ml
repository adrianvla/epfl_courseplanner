(* dune test: contracts of the loader, and properties of the projection under random plans *)
open Course

let failures = ref 0

let check name ok =
  if not ok then (
    incr failures;
    Printf.printf "FAIL %s\n" name)

let contains s sub =
  let n = String.length sub in
  let rec go i = i + n <= String.length s && (String.sub s i n = sub || go (i + 1)) in
  go 0

let data =
  Filename.concat
    (Filename.dirname Sys.executable_name |> Filename.dirname |> Filename.dirname)
    "data"

let data = if Sys.file_exists data then data else "../data"
let widgets = Layout_spec.default_widgets

(* ── codes are parsed, not trusted ── *)
let () =
  let ok s = Result.is_ok (Code.of_string s) in
  List.iter
    (fun s -> check ("code ok " ^ s) (ok s))
    [ "CS-302"; "MATH-203d"; "THESIS"; "SHS-MA1"; "MICRO-310a" ];
  List.iter
    (fun s -> check ("code rejected " ^ s) (not (ok s)))
    [ ""; "cs-302"; "CS--302"; "CS-302-"; "CS 302"; "-CS" ]

(* ── a copy of the data folder with one file changed must fail with a position ── *)
let copy_with file f =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "cp-test-%d" (Random.bits ()))
  in
  Sys.mkdir dir 0o755;
  let wrote_target = ref false in
  Array.iter
    (fun name ->
      let full = Filename.concat data name in
      if not (Sys.is_directory full) then (
        let src = In_channel.with_open_bin full In_channel.input_all in
        let text =
          if name = file then (
            wrote_target := true;
            f src)
          else src
        in
        Out_channel.with_open_bin (Filename.concat dir name) (fun oc ->
            output_string oc text)))
    (Sys.readdir data);
  if not !wrote_target then
    Out_channel.with_open_bin (Filename.concat dir file) (fun oc -> output_string oc (f ""));
  dir

let rejects name file f expect =
  match Load.folder ~widgets (copy_with file f) with
  | _ -> check (name ^ ": accepted") false
  | exception Load.Invalid errs ->
      let has_pos = List.exists (fun e -> contains e (file ^ ":")) errs in
      let mentions = List.exists (fun e -> contains e expect) errs in
      check (name ^ ": position") has_pos;
      check (name ^ ": says " ^ expect ^ " in " ^ String.concat " | " errs) mentions

let () =
  let w, edits, layouts = Load.folder ~widgets data in
  check "loads" (List.length w.initial.courses > 200);
  check "edits empty" (edits = []);
  check "layouts loaded" (List.length layouts >= 2);
  rejects "unknown field" "plan.sexp"
    (fun s -> s ^ "\n(course CS-302 want (colour red))\n")
    "colour";
  rejects "unknown code" "plan.sexp" (fun s -> s ^ "\n(course XX-999 want)\n") "XX-999";
  rejects "plan cycle" "plan.sexp"
    (fun s -> s ^ "\n(requires CS-202 CS-302)\n(requires CS-302 CS-202)\n")
    "cycle";
  rejects "bad code" "plan.sexp" (fun s -> s ^ "\n(course cs-302 want)\n") "cs-302";
  rejects "unknown widget" "layout.sexp"
    (fun _ -> "(layout x (column (weight 1 clock)))")
    "clock";
  rejects "unknown edit code" "edits.sexp" (fun _ -> "(set ZZ-1 want)") "ZZ-1"

(* ── round trip: what the tui writes, the loader reads back to the same state ── *)
let () =
  let w, _, layouts = Load.folder ~widgets data in
  let some = List.filteri (fun i _ -> i < 5) w.initial.courses in
  let edits =
    List.concat_map
      (fun x ->
        [
          Edit.Set (code x, Want { sure = false; pin = None });
          Edit.Rate (code x, Some 2.5);
        ])
      some
    @ [
        Edit.Set_program
          Program.{ bachelor = "IN"; master = "SC"; minor = None; shared = w.available.shared };
        Edit.Note (code (List.hd some), Some "verify syllabus");
        Edit.Set_constraints
          (w.initial.constraints
          @ [
              Plan_constraint.
                {
                  label = None;
                  source = "exercises or start >= 10h";
                  spec =
                    Result.get_ok
                      (Filter_format.parse_constraint ~profile:w.profile w.categories
                         "exercises or start >= 10h");
                  hard = false;
                  enabled = true;
                };
              Plan_constraint.
                {
                  label = None;
                  source = "not fri";
                  spec =
                    Result.get_ok
                      (Filter_format.parse_constraint ~profile:w.profile w.categories
                         "not fri");
                  hard = true;
                  enabled = false;
                };
            ]);
        Edit.Set_timeline
          Profile.
            {
              w.initial.timeline with
              master_start = Profile.shift_sem w.initial.timeline.master_start (-1);
            };
      ]
  in
  let dir = copy_with "edits.sexp" (fun _ -> Write.edits w.initial edits) in
  Write.save (Filename.concat dir "layout.sexp") (Write.layouts layouts);
  let _, back, layouts' = Load.folder ~widgets dir in
  check "edits round trip" (Edit.replay w.initial back = Edit.replay w.initial edits);
  check "layout round trip" (layouts' = layouts)

(* ── the projection, under many random plans ── *)
let properties (w : World.t) st label =
  let p = w.profile in
  let cs, r = World.project w st in
  let idx = Plan.index cs in
  let free x =
    match x.choice with
    | Want { pin = None; _ } -> true
    | _ -> false
  in
  List.iter
    (fun x ->
      match slot x with
      | Some t when free x ->
          check (label ^ ": offered " ^ Code.to_string (code x)) (possible p x t);
          check
            (label ^ ": ahead " ^ Code.to_string (code x))
            (Sem.index t > Sem.index p.now);
          (* every required prerequisite that is itself placed comes strictly before *)
          Prereq.into w.prereqs (code x)
          |> List.filter (fun (e : Prereq.edge) -> e.kind = Required)
          |> List.iter (fun (e : Prereq.edge) ->
              let placed =
                List.filter_map
                  (fun b -> Option.bind (Code.Map.find_opt b idx) slot)
                  e.before
              in
              if placed <> [] then
                check
                  (label ^ ": order " ^ Check.alternatives e ^ " < "
                  ^ Code.to_string (code x))
                  (List.exists (fun b -> Sem.index b < Sem.index t) placed))
      | _ -> ())
    cs;
  check
    (label ^ ": every chosen course placed or reported")
    (List.for_all
       (fun x ->
         (not (chosen x))
         || slot x <> None
         || List.exists (Code.equal (code x)) r.unplaced)
       cs)

let () =
  let w, _, _ = Load.folder ~widgets data in
  properties w w.initial "your plan";
  (let cs, _ = World.project w w.initial in
   List.iter
     (fun t ->
       check
         ("your plan: cap " ^ Sem.to_string t)
         (not (Profile.over_cap w.profile (Plan.sem_ects ~grades:w.initial.grades cs t))))
     (Profile.future w.profile));
  Random.init 42;
  let pool = Array.of_list w.initial.courses in
  for i = 1 to 150 do
    let edits =
      List.init
        (1 + Random.int 12)
        (fun _ ->
          let x = pool.(Random.int (Array.length pool)) in
          match x.choice with
          | Took _ -> Edit.Rate (code x, Some (1. +. Random.float 2.))
          | _ ->
              let c =
                [|
                  Out; Want { sure = true; pin = None }; Want { sure = false; pin = None };
                |].(Random.int 3)
              in
              Edit.Set (code x, c))
    in
    properties w (Edit.replay w.initial edits) (Printf.sprintf "random %d" i)
  done

let () =
  if !failures > 0 then (
    Printf.printf "%d failed\n" !failures;
    exit 1)
  else print_endline "all ok"
