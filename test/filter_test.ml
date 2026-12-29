open Course
open App

let world, edits, layouts = Load.folder ~widgets:Widgets.names "../data"
let initial = init world edits layouts
let parse = Filter_format.parse world.categories
let check condition message = if not condition then failwith message

let expect text test =
  let predicate =
    match parse text with
    | Ok f -> f
    | Error msg -> failwith msg
  in
  List.iter
    (fun x ->
      check
        (Filter.matches world.profile predicate x = test x)
        (text ^ " on " ^ Code.to_string (code x)))
    (courses initial)

let () =
  let cs x = String.starts_with ~prefix:"CS-" (Code.to_string (code x)) in
  (* clean infix syntax + backward-compatible S-expression syntax *)
  expect "BA and dept cs" (fun x -> (not (is_master x)) && cs x);
  expect "MA or not (ects >= 4cr)" (fun x -> is_master x || ects x < 4);
  expect "listed minor and spring" (fun x ->
      List.mem In_minor x.info.listed && List.mem Sem.Spring x.info.offer.seasons);
  expect "in or maybe" chosen;
  expect "is option" (fun x -> Category.name x.counts.id = "ba/option");
  expect "ba/block/*" (fun x -> Category.matches_pattern "ba/block/*" x.counts.id);
  expect "ba/proped/*" (fun x -> Category.matches_pattern "ba/proped/*" x.counts.id);
  expect "*/option" (fun x -> Category.matches_pattern "*/option" x.counts.id);
  expect "core" (fun x -> Category.matches_pattern "ma/core/*" x.counts.id);
  expect "(all (level BA) (department cs))" (fun x -> (not (is_master x)) && cs x);
  expect "(any (level master) (not (ects >= 4cr)))" (fun x -> is_master x || ects x < 4);
  expect "(all (listed minor) (season spring))" (fun x ->
      List.mem In_minor x.info.listed && List.mem Sem.Spring x.info.offer.seasons);
  expect "(any (status in) (status maybe))" chosen;
  expect "(is option)" (fun x -> Category.name x.counts.id = "ba/option");
  expect "(group core)" (fun x -> Category.matches_pattern "ma/core/*" x.counts.id);
  expect "sem >= MA1" (fun x ->
      Option.fold ~none:false ~some:(Profile.is_master world.profile) (slot x));
  expect "compulsory" (fun x -> x.counts.compulsory);
  check (parse "Data Science" = parse "(search \"Data Science\")") "plain text";
  let x = List.hd (courses initial) in
  List.iter
    (fun text -> check (Filter.matches world.profile (Result.get_ok (parse text)) x) text)
    [
      String.lowercase_ascii x.info.name;
      "(code " ^ Code.to_string (code x) ^ ")";
      Printf.sprintf "(name %S)" x.info.name;
    ];
  List.iter
    (fun text -> check (Result.is_error (parse text)) text)
    [
      "(all";
      "(not)";
      "(search two words)";
      "(bogus x)";
      "(is no-such-category)";
      "(not (group no-such-group))";
      "(level phd)";
      "(ects >= many)";
      "start >= 13";
      "start >= 13cr";
      "ects >= 6";
      "ects >= 6h";
      "grade >= 4h";
      "grade >= 4cr";
      "(all) (any)";
    ]

let type_text m s =
  String.fold_left (fun m c -> update m (Filter_edit (Insert (Uchar.of_char c)))) m s

let draft m text = type_text (update (update m Filter_start) (Filter_edit Clear)) text
let apply m text = update (draft m text) Filter_apply

let () =
  let preview = draft initial "(all (level BA) (department CS))" in
  let applied = update preview Filter_apply in
  check (visible preview = visible applied && visible applied <> []) "live preview";
  check (courses applied = courses initial && not (dirty applied)) "plan unchanged";
  let bad = update (draft applied "(not") Filter_apply in
  check (Option.is_some (filter_draft bad) && visible bad = visible applied) "invalid apply";
  let empty = draft applied "(any)" in
  check (update empty Filter_cancel = applied) "cancel restores selection and filter";
  let empty = update empty Filter_apply in
  check (selected empty = None) "empty selection";
  List.iter
    (fun msg -> check (update empty msg = empty) "hidden edit")
    [ Cycle; Left; Right; Auto; Rate (Some 1.); Nudge 0.5 ];
  check (visible (update empty Filter_clear) = visible initial) "clear";
  let out = apply initial "(status out)" in
  let changed = update out Cycle in
  check (changed.cursor <> out.cursor) "selection after changing status";
  check (visible (update changed Undo) = visible out) "undo";
  let text = String.make 110 'x' in
  List.iter
    (fun m ->
      List.iter (fun size -> ignore (View.draw m size)) [ (132, 38); (60, 15); (24, 7) ])
    [ bad; empty; preview; update preview (Filter_edit Help); draft applied text ];
  let edit = Filter_editor.update world in
  let e = Filter_editor.start_filter Filter_editor.empty in
  let e = edit (edit e (Insert (Uchar.of_int 0xe9))) (Insert (Uchar.of_char 'b')) in
  check ((edit (edit e Left) Backspace).text = "b") "UTF-8 backspace";
  check ((edit (edit e Home) Delete).text = "b") "UTF-8 delete";
  print_endline "filter tests passed"

let () =
  let edit = Filter_editor.update world in
  let buffer text = (Option.get (filter_draft (draft initial text))).editor in
  let tab e = edit e (Complete 1) in
  let complete text = (tab (buffer text)).text in
  check (complete "BA and dep" = "BA and dept ") "infix field completion";
  check (complete "cat ba/blo" = "cat ba/block/") "tree category wildcard completion";
  check (complete "dept cs" = "dept CS ") "department completion";
  check (complete "block " = "block * ") "block wildcard completion";
  let first = tab (buffer "core c") in
  let second = tab first in
  check
    (second.text <> first.text && (edit second (Complete (-1))).text = first.text)
    "cycle core completion";
  check (complete "start >" = "start > ") "comparison completion";
  check ((tab (tab (buffer "start >"))).text = "start >= ") "cycle comparison completion";
  let sample = "(lab or lecture) -> start >= 10h and name \"a (b)\"" in
  check
    (String.concat ""
       (List.map (fun (t : Expr_lexer.token) -> t.word) (Expr_lexer.tokens sample))
    = sample)
    "lossless highlighting";
  print_endline "completion tests passed"
