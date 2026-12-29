open Notty

(* Colour incomplete expressions too. Only Filter_format decides validity. *)
let background = A.(bg (gray 3))
let label attr = I.string A.(background ++ attr)
let expression = Filter_syntax.render ~base:background

let input (e : Filter_editor.t) cols =
  let before = String.sub e.text 0 e.caret in
  let skip = max 0 (I.width (I.string A.empty before) - cols + 1) in
  I.hcrop skip 0 (Filter_syntax.render ~base:background ~caret:e.caret e.text)

let suggestions world e =
  let t = Filter_editor.suggestions world e in
  let n = List.length t.choices in
  let offset = Option.value ~default:0 t.index in
  let item k =
    let i = (offset + k) mod n in
    let word = List.nth t.choices i in
    let base = if t.index = Some i then A.(background ++ st reverse) else background in
    let image =
      if t.head then I.string A.(base ++ Filter_syntax.style Head word) word
      else Filter_syntax.render ~base word
    in
    I.(image <|> string background "  ")
  in
  if n = 0 then []
  else
    [
      I.hcat
        (label A.(fg cyan) (Printf.sprintf "%d/%d  " (offset + 1) n)
        :: List.init (min n 10) item);
    ]

let draw world (e : Filter_editor.t) count (w, h) screen =
  let categories = world.World.categories in
  let cols = min 76 w in
  let inner = max 1 (cols - 4) in
  let accent = A.(fg cyan ++ st bold) in
  let line img = I.(hsnap ~align:`Left cols (pad ~l:2 (hsnap ~align:`Left inner img))) in
  let status =
    match e.parsed with
    | Ok _ ->
        label
          (if count = 0 then Widget_base.warn else Widget_base.good)
          (Printf.sprintf "%d matching course%s" count (if count = 1 then "" else "s"))
    | Error msg ->
        (* Quoted sexp atoms can decode to control bytes. *)
        label Widget_base.bad (String.escaped msg)
  in
  let help =
    let hint = expression in
    if not e.help then
      suggestions world e
      @ [
          hint "(all (level BA) (department CS))";
          hint "(any (season spring) (not (search \"data science\")))";
        ]
    else
      let ids = List.map (fun (c : Category.t) -> Category.name c.id) categories in
      let groups =
        List.filter_map (fun (c : Category.t) -> c.group) categories
        |> List.sort_uniq compare
      in
      let names head values =
        if values = [] then []
        else [ Widget_base.flow inner (List.map hint (head :: values)) ]
      in
      [
        hint "(all F ...)   (any F ...)   (not F)   compulsory   in-master";
        hint "(level BA|MA)   (department CS)   (listed bachelor|master|minor)";
        hint "(search TEXT)   (code TEXT)   (name TEXT)   (ects >= 4)";
        hint "(status in|maybe|out|taken)   (season autumn|spring)";
      ]
      @ names "(is ID)" ids @ names "(group G)" groups
  in
  let rows =
    if h < 3 then [ input e inner; status ]
    else
      [ label accent "Course filter"; input e inner; status ]
      @ help
      @ [
          label accent "Tab complete   F1 help   Enter apply   Esc cancel   Ctrl-U clear";
        ]
  in
  let margin = if h >= List.length rows + 2 then 1 else 0 in
  let box = I.(vcat (List.map line rows) |> pad ~t:margin ~b:margin) in
  let box = I.vsnap ~align:`Top (min h (I.height box)) box in
  let panel = I.(box </> char background ' ' cols (height box)) in
  I.(vsnap h (hsnap w panel) </> screen)
