open Notty

(* ══ filter popup: uses shared Popup chrome and Paint.filter_expr highlighting ══ *)
let bg = Theme.popup_bg
let label attr = Canvas.text ~back:bg attr
let expression = Paint.filter_expr ~back:bg

let input (e : Filter_editor.t) cols =
  let before = String.sub e.text 0 e.caret in
  let skip = max 0 (Canvas.text_width before - cols + 1) in
  I.hcrop skip 0 (Paint.filter_expr ~back:bg ~caret:e.caret e.text)

let suggestions world e =
  let t = Filter_editor.suggestions world e in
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

let draw world (e : Filter_editor.t) count size screen =
  let categories = world.World.categories in
  let inner = Popup.inner_width ~max_width:78 size in
  let status =
    match e.parsed with
    | Ok _ ->
        label
          (if count = 0 then Theme.warn else Theme.good)
          (Printf.sprintf "%d matching course%s" count (if count = 1 then "" else "s"))
    | Error msg ->
        (* Quoted sexp atoms can decode to control bytes. *)
        label Theme.bad (String.escaped msg)
  in
  let help =
    if not e.help then
      suggestions world e
      @ [
          expression "(all (level BA) (department CS))";
          expression "(any (season spring) (not (search \"data science\")))";
        ]
    else
      let ids = List.map (fun (c : Category.t) -> Category.name c.id) categories in
      let groups =
        List.filter_map (fun (c : Category.t) -> c.group) categories
        |> List.sort_uniq compare
      in
      let names head values =
        if values = [] then []
        else [ Canvas.flow ~back:bg inner (List.map expression (head :: values)) ]
      in
      [
        expression "(all F ...)   (any F ...)   (not F)   compulsory   in-master";
        expression "(level BA|MA)   (department CS)   (listed bachelor|master|minor)";
        expression "(search TEXT)   (code TEXT)   (name TEXT)   (ects >= 4)";
        expression "(status in|maybe|out|taken)   (season autumn|spring)";
      ]
      @ names "(is ID)" ids @ names "(group G)" groups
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
  let prompt = I.(label Theme.accent_bold "/ " <|> input e (max 1 (inner - 2))) in
  let rows = [ prompt; status ] @ help in
  Popup.overlay ~title:"Course filter" ~footer ~max_width:78 size rows screen
