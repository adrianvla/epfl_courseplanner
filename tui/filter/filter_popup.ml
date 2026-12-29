open Notty

(* ══ unified expression popup: shared by catalogue filter (/) and constraint editor ══ *)
let bg = Theme.popup_bg
let label attr = Canvas.text ~back:bg attr
let expression = Paint.filter_expr ~back:bg

let input (e : Filter_editor.t) cols =
  let before = String.sub e.text 0 e.caret in
  let skip = max 0 (Canvas.text_width before - cols + 1) in
  I.hcrop skip 0 (Paint.filter_expr ~back:bg ~caret:e.caret e.text)

let suggestions ~constraints world e =
  let t = Filter_editor.suggestions ~constraints world e in
  let n = List.length t.choices in
  let offset = Option.value ~default:0 t.index in
  let item k =
    let i = (offset + k) mod n in
    let word = List.nth t.choices i in
    let back = if t.index = Some i then Theme.on bg Theme.caret_style else bg in
    let force_kind = if t.head then Some Filter_syntax.Head else None in
    I.(Paint.filter_expr ~back ?force_kind word <|> Canvas.space ~back:bg 2)
  in
  if n = 0 then []
  else
    [
      I.hcat
        (label Theme.accent (Printf.sprintf "%d/%d  " (offset + 1) n)
        :: List.init (min n 10) item);
    ]

let syntax_help ~constraints categories inner =
  let blocks = Filter.block_names categories in
  let cores = Filter.core_names categories in
  let others = Filter.other_category_names categories in
  let groups =
    List.filter_map (fun (c : Category.t) -> c.group) categories
    |> List.sort_uniq compare
  in
  let names head values =
    if values = [] then []
    else [ Canvas.flow ~back:bg inner (List.map expression (head :: values)) ]
  in
  (if constraints then
     [
       expression "max-load 42   no-clash [lecture or lab]   prereqs-met   recommended-met   offered";
       expression "at-least 22 ects (block a)   at-most 10 ects (BA and in-master)";
     ]
   else [])
  @ [
      expression "A and B   A or B   not A   A -> B   (parentheses only for grouping)";
      expression "start >= 10   end <= 18   mon..fri   lecture   exercises   lab   untimed";
      expression "before MA1|COM-300   after BA4|CS-202   sem < MA2   autumn   spring";
      expression "BA   MA   section SC   in-section   dept CS   ects >= 4   in|maybe|out|taken";
      expression "compulsory   in-master   code COM-300   name \"text\"   every (...)   any (...)";
    ]
  @ names "block:" blocks
  @ names "core:" cores
  @ names "is:" others
  @ names "group:" groups

let draw_expr ~constraints ~title ?subtitle ~prompt_prefix ~status ~examples ~footer
    world (e : Filter_editor.t) size screen =
  let inner = Popup.inner_width ~max_width:86 size in
  let help =
    if not e.help then suggestions ~constraints world e @ List.map expression examples
    else syntax_help ~constraints world.World.categories inner
  in
  let prompt =
    I.(
      label Theme.accent_bold prompt_prefix
      <|> input e (max 1 (inner - Canvas.text_width prompt_prefix)))
  in
  let rows = [ prompt; status ] @ help in
  Popup.overlay ~title ?subtitle ~footer ~max_width:86 size rows screen

let draw world (e : Filter_editor.t) count size screen =
  let status =
    match e.parsed with
    | Ok _ ->
        label
          (if count = 0 then Theme.warn else Theme.good)
          (Printf.sprintf "%d matching course%s" count (if count = 1 then "" else "s"))
    | Error msg -> label Theme.bad (String.escaped msg)
  in
  let footer =
    Canvas.hjoin ~sep:(Canvas.space ~back:bg 2)
      [
        Paint.key_hint ~back:bg "Tab" "complete";
        Paint.key_hint ~back:bg "F1" "syntax";
        Paint.key_hint ~back:bg "Enter" "apply";
        Paint.key_hint ~back:bg "Esc" "cancel";
        Paint.key_hint ~back:bg "Ctrl-U" "clear";
      ]
  in
  draw_expr ~constraints:false ~title:"Course filter" ~prompt_prefix:"/ " ~status
    ~examples:
      [
        "block c and in-section   ·   core cg and start >= 10";
        "exercises or start >= 10   ·   out and not fri and before MA1";
      ]
    ~footer world e size screen

let draw_constraint (f : Frame.t) ~editing ~hard (e : Filter_editor.t) size screen =
  let title = if editing then "Edit constraint" else "New constraint" in
  let subtitle =
    Canvas.text ~back:bg
      (if hard then Theme.accent_bold else Theme.warn)
      (if hard then "hard (blocking)" else "soft (advisory)")
  in
  let status =
    match Filter_format.parse_constraint ~profile:f.p f.w.categories e.text with
    | Error msg -> label Theme.bad (String.escaped msg)
    | Ok spec -> (
        let probe : Plan_constraint.t =
          { source = String.trim e.text; spec; hard; enabled = true }
        in
        let ev =
          Plan_constraint.evaluate f.p f.w.prereqs f.w.assumed f.cs f.projection probe
        in
        match ev.status with
        | Satisfied -> label Theme.good ("✓ " ^ ev.detail)
        | Disabled -> label Theme.dim "disabled"
        | Advisory | Violated ->
            let stat_attr = if ev.status = Violated then Theme.bad else Theme.warn in
            let preview =
              ev.violators
              |> List.filteri (fun i _ -> i < 5)
              |> List.map (Paint.code ~back:bg f)
            in
            let more =
              if List.length ev.violators > 5 then
                [ label Theme.dim (Printf.sprintf "+%d" (List.length ev.violators - 5)) ]
              else []
            in
            I.hcat
              ([ label stat_attr (ev.detail ^ if preview = [] then "" else ": ") ]
              @ [ Canvas.hjoin ~sep:(Canvas.space ~back:bg 1) (preview @ more) ]))
  in
  let footer =
    Canvas.hjoin ~sep:(Canvas.space ~back:bg 2)
      [
        Paint.key_hint ~back:bg "Tab" "complete";
        Paint.key_hint ~back:bg "F1" "syntax";
        Paint.key_hint ~back:bg "Ctrl-T" "hard/soft";
        Paint.key_hint ~back:bg "Enter" "save";
        Paint.key_hint ~back:bg "Esc" "cancel";
      ]
  in
  draw_expr ~constraints:true ~title ~subtitle ~prompt_prefix:"constraint: " ~status
    ~examples:
      [
        "exercises or start >= 10   ·   no-clash (lecture or lab)   ·   not fri";
        "fri -> end <= 12   ·   max-load 36   ·   block c -> before MA1";
      ]
    ~footer f.w e size screen
