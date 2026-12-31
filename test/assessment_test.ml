(* the course book's grading as data: loading it, and filtering/constraining on it *)
open Course

let check ok label = if not ok then failwith ("FAIL: " ^ label)
let world, _, _ = Load.folder ~widgets:Widgets.names "../data"
let p = world.profile
let find c = List.find (fun x -> Code.to_string (code x) = c) world.initial.courses
let parse s = Filter_format.parse_expr ~profile:p world.categories s
let holds s x = match parse s with Ok f -> Filter.matches p f x | Error e -> failwith (s ^ ": " ^ e)

let () =
  (* NX-435: two writing assignments (50%), midterm (25%), final (25%), during the semester *)
  let nx = find "NX-435" in
  (match nx.info.about.assessment with
  | Some a ->
      check (Assessment.share Essay a = Some 50) "NX-435 essay share is 50%";
      check (Assessment.share Final a = Some 25) "NX-435 final share is 25%";
      check (Assessment.share Project a = Some 0) "NX-435 has no project (known 0, not unknown)";
      check ((Option.get a.exam).form = In_semester) "NX-435 is graded during the semester"
  | None -> check false "NX-435 has assessment data");
  check (nx.info.about.summary <> "") "NX-435 has a summary";

  (* the filter language over it *)
  check (holds "share essay > 0%" nx) "share essay > 0% matches NX-435";
  check (not (holds "share final >= 80%" nx)) "share final >= 80% does not match NX-435";
  check (holds "exam semester" nx && not (holds "exam written" nx)) "exam form predicate";
  let algebra = find "MATH-310" in
  check (holds "exam written and share final >= 80%" algebra) "MATH-310: written exam, final 100%";

  (* unknown weights never match, so constraints are written to let unknowns pass *)
  let unknown =
    List.find
      (fun x ->
        match x.info.about.assessment with
        | Some a -> List.exists (fun (q : Assessment.part) -> q.kind = Essay && q.weight = None) a.parts
        | None -> false)
      world.initial.courses
  in
  check (not (holds "share essay > 0%" unknown)) "an essay with unstated weight is not known to be > 0%";
  check (holds "not (share essay > 0%)" unknown) "so 'not (share essay > 0%)' lets it pass";

  (* printing and parsing are inverses for the new atoms *)
  List.iter
    (fun s ->
      match parse s with
      | Ok f -> (
          match parse (Filter.to_infix f) with
          | Ok g -> check (f = g) ("round trip: " ^ s)
          | Error e -> check false (s ^ " reprinted fails: " ^ e))
      | Error e -> check false (s ^ ": " ^ e))
    [ "share final >= 80%"; "exam oral"; "not (share essay > 0%)"; "share project <= 50%" ];

  (* typed literals: a bare number or a count is not a percentage *)
  check (Result.is_error (parse "share final >= 80")) "share needs a %";
  check (Result.is_error (parse "share final >= 120%")) "a share is at most 100%";
  check (Result.is_error (parse "share exam >= 50%")) "unknown part kind is an error";

  (* and as plan constraints *)
  List.iter
    (fun s ->
      check
        (Result.is_ok (Filter_format.parse_constraint ~profile:p world.categories s))
        ("constraint parses: " ^ s))
    [ "not (share essay > 0%)"; "not (share final > 80%)"; "not (exam oral)" ];
  print_endline "assessment tests passed"
