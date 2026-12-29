(* The widgets. Each is a pure function: frame -> width -> height -> image, so the layout
   can put any widget anywhere at any size. *)
open Notty
open Course

let dim = A.(fg lightblack)
let good = A.(fg green)
let warn = A.(fg yellow)
let bad = A.(fg red)
let bold = A.(st bold)
let strong = A.(fg white ++ st bold)
let lit_bg = A.(bg (gray 4))
let required = A.(fg magenta)
let recommended = A.(fg cyan)

let kind_attr : Prereq.kind -> A.t = function
  | Required -> required
  | Recommended -> recommended

(* ── everything derived once per frame ── *)
type frame = {
  m : App.model;
  w : World.t;
  p : Profile.t;
  st : Edit.state;
  cs : Course.t list;  (** projected *)
  idx : Course.t Code.Map.t;
  projection : Schedule.result;
  problems : Check.problem list;
  health : Health.t Code.Map.t;
  visible : Course.t list;
  selected : Course.t option;
  neighbours : Code.t list;  (** prerequisites and dependents of the selected course *)
}

let frame (m : App.model) =
  let w = m.world in
  let st = App.state m in
  let cs, projection = App.project m st in
  let idx = Plan.index cs in
  let selected = Option.bind m.cursor (fun c -> Code.Map.find_opt c idx) in
  let problems = World.problems w cs projection in
  let neighbours =
    match selected with
    | None -> []
    | Some selected ->
        List.concat_map
          (fun (e : Prereq.edge) -> e.before)
          (Prereq.into w.prereqs (code selected))
        @ List.map
            (fun (e : Prereq.edge) -> e.after)
            (Prereq.out_of w.prereqs (code selected))
  in
  {
    m;
    w;
    p = w.profile;
    st;
    cs;
    idx;
    projection;
    problems;
    health = Health.all w.prereqs problems cs;
    visible = App.ordered m st cs;
    selected;
    neighbours;
  }

let health_of f c = Option.value ~default:Health.ok (Code.Map.find_opt c f.health)
let name c = Code.to_string c

(* a course code, coloured the same way everywhere *)
let code_attr f c =
  let base =
    match ((health_of f c).level, Code.Map.find_opt c f.idx) with
    | Broken, _ -> bad
    | _, None -> dim (* not in the catalogue *)
    | _, Some x when not (counted x) -> (
        match Prereq.role f.w.prereqs c with
        | Some k -> A.(kind_attr k ++ st italic)
        | None -> dim)
    | _ -> Option.fold ~none:A.empty ~some:kind_attr (Prereq.role f.w.prereqs c)
  in
  if Some c = f.m.cursor then A.(base ++ lit_bg ++ st bold)
  else if Prereq.mem c f.neighbours then A.(base ++ st bold ++ st underline)
  else base

(* ── text helpers ── *)
type cell = { text : string; attr : A.t; right : bool }

let cell ?(attr = A.empty) ?(right = false) text = { text; attr; right }
let text_width s = I.width (I.string A.empty s)

(* cut to [w] columns on code-point boundaries, ending in … when cut *)
let truncate w s =
  if w <= 0 then ""
  else if text_width s <= w then s
  else
    let rec go i cols =
      if i >= String.length s then i
      else
        let n = Uchar.utf_decode_length (String.get_utf_8_uchar s i) in
        let cw = text_width (String.sub s i n) in
        if cols + cw > w - 1 then i else go (i + n) (cols + cw)
    in
    String.sub s 0 (go 0 0) ^ "…"

let widths rows =
  let n = List.fold_left (fun k r -> max k (List.length r)) 0 rows in
  List.init n (fun i ->
      List.fold_left
        (fun w r ->
          match List.nth_opt r i with
          | Some c -> max w (text_width c.text)
          | None -> w)
        0 rows)

let row ?(back = A.empty) ws cells =
  let one i c =
    let img =
      I.hsnap
        ~align:(if c.right then `Right else `Left)
        (List.nth ws i)
        (I.string A.(c.attr ++ back) c.text)
    in
    if i = 0 || List.nth ws i = 0 then img else I.(string back "  " <|> img)
  in
  I.hcat (List.mapi one cells)

let flow w imgs =
  List.fold_left
    (fun lines img ->
      match lines with
      | line :: rest when I.width line + 1 + I.width img <= w ->
          I.(line <|> void 1 1 <|> img) :: rest
      | _ -> img :: lines)
    [] imgs
  |> List.rev |> I.vcat

let fit w h img =
  I.vsnap ~align:`Top h (I.hsnap ~align:`Left w (I.hcrop 0 (max 0 (I.width img - w)) img))
