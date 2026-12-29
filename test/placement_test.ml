open Course

let check ok label = if not ok then failwith label
let world, _, layouts = Load.folder ~widgets:Widgets.names "../data"
let code_of s = Result.get_ok (Code.of_string s)
let sem s = Result.get_ok (Sem.of_string s)
let model = { (App.init world [] layouts) with cursor = Some (code_of "CS-358a") }
let f = Widget_base.frame model
let x = Option.get f.selected

let () =
  let target = sem "A28" in
  let preview = Placement.inspect world f.st f.cs f.projection x target in
  let moved = App.update model Right in
  let actual = Widget_base.frame moved in
  check (preview.before = 37 && preview.demand = 45 && preview.after = 39) "load preview";
  check (preview.after = Plan.sem_ects actual.cs target) "actual load";
  check
    (List.exists
       (fun (m : Placement.move) ->
         Code.equal m.course (code_of "NX-422")
         && m.previous = Some target
         && m.next = Some (sem "A29"))
       preview.moves)
    "displaced course";
  check
    (preview.moves = Placement.changes ~except:(code x) f.projection actual.projection)
    "actual moves";
  check (restriction world.profile x (sem "S28") = Some Not_offered) "season";
  let nx = Code.Map.find (code_of "NX-422") f.idx in
  check (restriction world.profile nx (sem "A27") = Some Before_master) "master start";
  let maybe = Widget_base.frame (App.update model Cycle) in
  let tentative =
    Placement.inspect world maybe.st maybe.cs maybe.projection (Option.get maybe.selected)
      target
  in
  check (tentative.demand = tentative.before) "tentative credits";
  List.iter
    (fun m ->
      let expanded = App.update m Constraints in
      check
        (expanded.edits = m.App.edits && App.courses expanded = App.courses m)
        "read only";
      List.iter
        (fun ((w, h) as size) ->
          let _, img = View.draw expanded size in
          check (Notty.I.width img = w && Notty.I.height img = h) "screen size")
        [ (132, 38); (80, 24); (40, 12); (24, 7) ])
    [ model; moved; App.update moved Next_layout ];
  print_endline "placement tests passed"
