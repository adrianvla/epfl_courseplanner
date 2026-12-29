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
  expect "(all (level BA) (department cs))" (fun x -> (not (is_master x)) && cs x);
  expect "(any (level master) (not (ects >= 4)))" (fun x -> is_master x || ects x < 4);
  expect "(all (listed minor) (season spring))" (fun x ->
      List.mem In_minor x.info.listed && List.mem Sem.Spring x.info.offer.seasons);
  expect "(any (status in) (status maybe))" chosen;
  expect "(is option)" (fun x -> Category.name x.counts.id = "option");
  expect "(group core)" (fun x -> x.counts.group = Some "core");
  expect "in-master" (fun x ->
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
  let e = Filter_editor.start Filter_editor.empty in
  let e = edit (edit e (Insert (Uchar.of_int 0xe9))) (Insert (Uchar.of_char 'b')) in
  check ((edit (edit e Left) Backspace).text = "b") "UTF-8 backspace";
  check ((edit (edit e Home) Delete).text = "b") "UTF-8 delete";
  print_endline "filter tests passed"

let () =
  let edit = Filter_editor.update world in
  let buffer text = (Option.get (filter_draft (draft initial text))).editor in
  let tab e = edit e (Complete 1) in
  let complete text = (tab (buffer text)).text in
  check (complete "(all (level BA) (dep" = "(all (level BA) (department ") "nested head";
  check
    (complete "(all (name \"a ) b\") (lev" = "(all (name \"a ) b\") (level ")
    "quoted parentheses";
  check (complete "(group co" = "(group core") "group completion";
  check (complete "(department cs" = "(department CS") "department completion";
  check (complete "CS-358a" = "CS-358a") "plain code completion";
  let common = tab (buffer "(is bl") in
  check (common.text = "(is block-") "common prefix";
  let first = tab common in
  let second = tab first in
  check
    (second.text <> first.text && (edit second (Complete (-1))).text = first.text)
    "cycle";
  let mid = edit (buffer "(level B)") Left in
  check ((tab mid).text = "(level BA)") "keep suffix";
  let finished = buffer "(level BA)" in
  check ((tab finished).text = finished.text) "single expression";
  let sample = "(all (is block-a) (search \"a (b)\"))" in
  check
    (String.concat ""
       (List.map (fun (t : Filter_syntax.token) -> t.word) (Filter_syntax.tokens sample))
    = sample)
    "lossless highlighting";
  print_endline "completion tests passed"
