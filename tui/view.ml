(* Drawing the model as a Notty image. Pure: model in, image out. *)
open Notty
open Course
open App

let dim = A.(fg lightblack)
let good = A.(fg green)
let warn = A.(fg yellow)
let bad = A.(fg red)
let bold = A.(st bold)
let lit_bg = A.(bg (gray 4))

(* ── aligned rows ── *)
type cell = { text : string; attr : A.t; right : bool }

let cell ?(attr = A.empty) ?(right = false) text = { text; attr; right }
let text_width s = I.width (I.string A.empty s)

let widths rows =
  let n = List.fold_left (fun k r -> max k (List.length r)) 0 rows in
  List.init n (fun i ->
      List.fold_left
        (fun w r ->
          match List.nth_opt r i with
          | Some c -> max w (text_width c.text)
          | None -> w)
        0 rows)

(* empty columns take no space; a lit row gets the background across its gaps too *)
let row ?(lit = false) ws cells =
  let back = if lit then lit_bg else A.empty in
  let one i c =
    let align = if c.right then `Right else `Left in
    let img = I.hsnap ~align (List.nth ws i) (I.string A.(c.attr ++ back) c.text) in
    if i = 0 || List.nth ws i = 0 then img else I.(void 2 1 <|> img)
  in
  let img = I.hcat (List.mapi one cells) in
  if lit then I.(img </> char lit_bg ' ' (width img) 1) else img

let wrap w attr text =
  String.split_on_char ' ' text
  |> List.fold_left
       (fun lines word ->
         match lines with
         | line :: rest when String.length line + 1 + String.length word <= w ->
             (line ^ " " ^ word) :: rest
         | _ -> word :: lines)
       []
  |> List.rev_map (I.string attr)
  |> I.vcat

(* ── the course list ── *)
let course_cells x =
  let status =
    match x.status with
    | Done -> cell ~attr:dim "done"
    | Jan -> cell "Jan"
    | In -> cell ""
    | Maybe -> cell ~attr:dim "maybe"
    | Check _ -> cell ~attr:warn "check"
  in
  let mark =
    match current_issue x with
    | Some (Not_given | Too_early) -> cell ~attr:bad "✗"
    | Some (Unsure_year _) -> cell ~attr:warn "?"
    | _ -> cell ""
  in
  let attr = if x.status = Maybe then dim else A.empty in
  [
    status;
    mark;
    cell ~attr x.code;
    cell ~attr x.name;
    cell ~attr ~right:true (string_of_int x.ects);
    cell ~attr:dim (bucket_name x.bucket);
  ]

let header cs = function
  | None -> I.string bold "Bench"
  | Some t ->
      let ba, ma = Plan.split cs t in
      let split =
        if ba > 0 && ma > 0 then I.string dim (Printf.sprintf "   %d + %d master" ba ma)
        else I.empty
      in
      I.hcat
        [
          I.string bold (Sem.label t);
          I.string A.empty (Printf.sprintf "   %d" (ba + ma));
          split;
        ]

(* what each screen line is, before drawing *)
type line = Header of Sem.t option | Course of Course.t | Blank

let layout cs =
  slots
  |> List.concat_map (fun slot ->
      let here = List.filter (fun x -> x.slot = slot) cs in
      (Header slot :: List.map (fun x -> Course x) here) @ [ Blank ])

let cursor_line m lines =
  let rec find i = function
    | [] -> 0
    | Course x :: _ when x.code = m.cursor -> i
    | _ :: rest -> find (i + 1) rest
  in
  find 0 lines

(* move [top] only when the cursor gets within 2 lines of an edge *)
let scroll h m =
  let lines = layout (courses m) in
  let cur = cursor_line m lines in
  let top =
    if cur < m.top + 2 then cur - 2
    else if cur > m.top + h - 3 then cur - h + 3
    else m.top
  in
  { m with top = max 0 (min (List.length lines - h) top) }

let course_list h m cs =
  let ws = widths (List.map course_cells cs) in
  layout cs
  |> List.filteri (fun i _ -> i >= m.top && i < m.top + h)
  |> List.map (function
    | Header slot -> header cs slot
    | Course x -> row ~lit:(x.code = m.cursor) ws (course_cells x)
    | Blank -> I.void 0 1)
  |> I.vcat

(* ── the side pane ── *)
let rules cs =
  let cells (r : Rules.t) =
    let have = r.have cs in
    let bound = if r.at_most then "≤" else "" in
    let attr = if Rules.ok cs r then good else bad in
    [ cell r.what; cell ~right:true ~attr (Printf.sprintf "%d/%s%d" have bound r.need) ]
  in
  let ws = widths (List.map cells Rules.all) in
  let section name rs = I.string bold name :: List.map (fun r -> row ws (cells r)) rs in
  I.vcat
    (section "Bachelor" Rules.bachelor @ [ I.void 0 1 ] @ section "Master" Rules.master)

let detail w x =
  let fits =
    Sem.future
    |> List.filter (possible x)
    |> List.map (fun t -> Sem.short t ^ if x.offer t = Offer.Unsure then "?" else "")
    |> String.concat " "
  in
  let where_to =
    if locked x then "taken"
    else if fits = "" then "not offered ahead"
    else "can go: " ^ fits
  in
  let problem =
    match current_issue x with
    | Some ((Not_given | Too_early) as i) -> [ wrap w bad (issue_text i) ]
    | Some (Unsure_year _ as i) -> [ wrap w warn (issue_text i) ]
    | _ -> []
  in
  let note =
    match x.status with
    | Check why -> [ wrap w warn why ]
    | _ -> []
  in
  I.vcat
    ([
       wrap w bold (x.code ^ "  " ^ x.name);
       I.string dim (Printf.sprintf "%d ECTS, %s" x.ects (bucket_name x.bucket));
       wrap w A.empty where_to;
     ]
    @ problem @ note)

(* ── the frame ── *)
let status_line m cs ~can_save =
  let failing = Rules.failing cs in
  let rules =
    if failing = [] then I.string good "all rules ok"
    else
      I.string bad
        ("failing: " ^ String.concat ", " (List.map (fun (r : Rules.t) -> r.what) failing))
  in
  let misplaced =
    match Plan.misplaced cs with
    | [] -> I.empty
    | l ->
        I.string bad
          (Printf.sprintf "   %s in a semester where it can't be"
             (String.concat ", " (List.map (fun x -> x.code) l)))
  in
  let changes =
    match List.length (Edit.compact Data.courses m.edits) with
    | 0 -> I.empty
    | 1 -> I.string dim "   1 change"
    | n -> I.string dim (Printf.sprintf "   %d changes" n)
  in
  let saving =
    if can_save then I.empty
    else I.string bad "   not saving: run from the project folder"
  in
  I.hcat [ rules; misplaced; changes; saving ]

let hints = I.string dim "↑↓ select   ←→ move   space in/maybe   u undo   q quit"

let draw (w, h) ~can_save m =
  let cs = courses m in
  let body_h = max 1 (h - 3) in
  let list = course_list body_h m cs in
  let side_w = w - I.width list - 3 in
  let body =
    if side_w >= 24 then
      I.(list <|> void 3 0 <|> vcat [ detail side_w (selected m); void 0 1; rules cs ])
    else list
  in
  I.vcat
    [ status_line m cs ~can_save; I.void 0 1; I.vsnap ~align:`Top body_h body; hints ]
