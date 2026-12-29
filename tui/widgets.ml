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
  selected : Course.t;
  neighbours : Code.t list;  (** prerequisites and dependents of the selected course *)
}

let frame (m : App.model) =
  let w = m.world in
  let st = App.state m in
  let cs, projection = App.project m st in
  let idx = Plan.index cs in
  let selected = Code.Map.find m.cursor idx in
  let problems = World.problems w cs projection in
  let neighbours =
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
  if Code.equal c (code f.selected) then A.(base ++ lit_bg ++ st bold)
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

(* ══ catalogue: choose courses, grouped by when they're given ══ *)
let choice_cell x =
  match x.choice with
  | Want { sure = true; _ } -> cell "in"
  | Want { sure = false; _ } -> cell ~attr:dim "maybe"
  | Out -> cell ""
  | Took (_, Passed) -> cell ~attr:dim "done"
  | Took (_, Pending) -> cell "Jan"
  | Took (_, Failed) -> cell ~attr:bad "failed"

let mark_cell f x =
  let h = health_of f (code x) in
  match (h.level, h.via) with
  | Broken, [] -> cell ~attr:bad "✗"
  | Broken, _ -> cell ~attr:bad "⊘"
  | Shaky, _ -> cell ~attr:warn "!"
  | Ok, _ when Code.Map.mem (code x) f.w.notes -> cell ~attr:warn "?"
  | Ok, _ -> cell " "

let rating_cell f x =
  let own = Code.Map.find_opt (code x) f.st.ratings in
  let attr r = if r >= 3. then good else if r >= 2.5 then A.empty else dim in
  match (own, World.interest f.w f.st (code x)) with
  | _, None -> cell ""
  | Some o, Some e when e > o -> cell ~attr:(attr e) (Rating.show o ^ "↑" ^ Rating.show e)
  | None, Some e -> cell ~attr:(attr e) ("↑" ^ Rating.show e)
  | Some o, Some _ -> cell ~attr:(attr o) (Rating.show o)

let level_cell x = cell ~attr:dim (if is_master x then "MA" else "BA")

(* the options, one column per plannable semester:
   ● lands here, ◆ pinned here, · could go here, ? maybe given, blank: can't *)
let strip_w = 4

let strip_labels f =
  I.hcat
    (List.map
       (fun t ->
         I.hsnap ~align:`Left strip_w (I.string dim (" " ^ Profile.short_tag f.p t)))
       (Profile.future f.p))

let strip ?(back = A.empty) f x =
  let mark t =
    let here = slot x = Some t in
    let s, attr =
      match x.choice with
      | Took _ -> (" ", A.empty)
      | Want { pin = Some _; _ } when here -> ("◆", strong)
      | Want _ when here -> ("●", if counted x then A.empty else dim)
      | _ when possible f.p x t ->
          ((if Offer.eval x.info.offer t = Offer.Unsure then "?" else "·"), dim)
      | _ -> (" ", A.empty)
    in
    let attr = if here && (health_of f (code x)).level = Broken then bad else attr in
    I.hsnap ~align:`Left strip_w (I.string A.(attr ++ back) (" " ^ s))
  in
  I.hcat (List.map mark (Profile.future f.p))

let group_name : App.group -> string = function
  | Autumn_only -> "Autumn"
  | Spring_only -> "Spring"
  | Either -> "Autumn or spring"
  | History -> "Taken"

type line = Header of App.group | Course of Course.t | Blank

let layout (m : App.model) st =
  let order = App.ordered m st in
  App.groups
  |> List.concat_map (fun gr ->
      match List.filter (fun x -> App.group m.world.profile x = gr) order with
      | [] -> []
      | here -> (Header gr :: List.map (fun x -> Course x) here) @ [ Blank ])

let cursor_line (m : App.model) lines =
  let rec find i = function
    | [] -> 0
    | Course x :: _ when Code.equal (code x) m.cursor -> i
    | _ :: rest -> find (i + 1) rest
  in
  find 0 lines

(* move [top] only when the cursor gets within 2 lines of an edge *)
let scroll h (m : App.model) =
  let lines = layout m (App.state m) in
  let cur = cursor_line m lines in
  let top =
    if cur < m.top + 2 then cur - 2
    else if cur > m.top + h - 3 then cur - h + 3
    else m.top
  in
  { m with top = max 0 (min (List.length lines - h) top) }

let catalogue f w h =
  let fixed = 40 + (strip_w * List.length (Profile.future f.p)) in
  let name_w = max 0 (min 34 (w - fixed)) in
  let cells x =
    [
      choice_cell x;
      mark_cell f x;
      level_cell x;
      cell ~attr:(code_attr f (code x)) (name (code x));
      cell
        ~attr:
          (if (health_of f (code x)).level = Broken then bad
           else if counted x then A.empty
           else dim)
        (truncate name_w x.info.name);
      cell ~attr:dim ~right:true (string_of_int (ects x));
      rating_cell f x;
    ]
  in
  let ws = widths (List.map cells f.cs) in
  let row_w =
    List.fold_left ( + ) 0 ws + (2 * (List.length (List.filter (fun w -> w > 0) ws) - 1))
  in
  let header gr =
    let chosen =
      List.filter
        (fun x -> App.group f.p x = gr && chosen x && App.matches f.m.filter x)
        f.cs
    in
    I.hcat
      [
        I.string bold (group_name gr);
        (if gr = History then I.empty
         else
           I.string dim
             (Printf.sprintf "   %d chosen, %d ECTS" (List.length chosen)
                (Plan.ects chosen)));
      ]
  in
  let line = function
    | Header gr -> header gr
    | Course x ->
        let x = Code.Map.find (code x) f.idx in
        let lit = Code.equal (code x) f.m.cursor in
        let back = if lit then lit_bg else A.empty in
        let r = I.hsnap ~align:`Left row_w (row ~back ws (cells x)) in
        let r = if lit then I.(r </> char lit_bg ' ' row_w 1) else r in
        I.(r <|> strip ~back f x)
    | Blank -> I.void 0 1
  in
  let search =
    if f.m.typing || f.m.filter <> "" then
      I.hcat
        [
          I.string strong ("/" ^ f.m.filter);
          (if f.m.typing then I.string A.(st blink) "_"
           else I.string dim "   (/ to change, Esc to clear)");
        ]
    else I.void row_w 1
  in
  let labels = I.(hsnap ~align:`Left row_w search <|> strip_labels f) in
  let lines = layout f.m f.st in
  fit w h
    (I.vcat
       (labels
       :: (lines
          |> List.filteri (fun i _ -> i >= f.m.top && i < f.m.top + h - 1)
          |> List.map line)))

(* ══ projection: your choices onto BA semesters, one column per track ══ *)
let earliest f codes =
  codes
  |> List.filter_map (fun c ->
      Option.bind (Code.Map.find_opt c f.idx) (fun x -> Option.map Sem.index (slot x)))
  |> List.fold_left min max_int

let projection f w h =
  let g = f.w.prereqs in
  (* tracks among the courses you chose or took *)
  let mine = List.filter (fun x -> x.choice <> Out) f.cs in
  let mine_g =
    List.filter
      (fun (e : Prereq.edge) ->
        List.exists (fun x -> Code.equal (code x) e.after) mine
        && List.exists
             (fun b -> List.exists (fun x -> Code.equal (code x) b) mine)
             e.before)
      g
  in
  let tracks =
    Prereq.components mine_g
    |> List.map (List.filter (fun c -> List.exists (fun x -> Code.equal (code x) c) mine))
    |> List.filter (fun grp -> List.length grp > 1 && earliest f grp < max_int)
    |> List.sort (fun a b -> compare (earliest f a) (earliest f b))
  in
  let in_tracks = List.concat tracks in
  let rows = Profile.span f.p in
  let at t c =
    Option.fold ~none:false ~some:(fun x -> slot x = Some t) (Code.Map.find_opt c f.idx)
  in
  let codes_img codes =
    I.vcat (List.map (fun c -> I.string (code_attr f c) (name c)) codes)
  in
  let track_column grp =
    let cells = List.map (fun t -> List.filter (at t) grp) rows in
    let occupied = List.mapi (fun i l -> if l = [] then None else Some i) cells in
    let first =
      List.fold_left (fun a o -> Option.fold ~none:a ~some:(min a) o) max_int occupied
    in
    let last =
      List.fold_left (fun a o -> Option.fold ~none:a ~some:(max a) o) (-1) occupied
    in
    let draw i codes =
      if codes <> [] then codes_img codes
      else if i > first && i < last then I.string dim "│"
      else I.empty
    in
    (String.concat "/" (List.map name (Prereq.sinks mine_g grp)), List.mapi draw cells)
  in
  let others t =
    List.filter (fun x -> slot x = Some t && not (Prereq.mem (code x) in_tracks)) f.cs
  in
  let load t =
    let n = Plan.sem_ects f.cs t in
    I.string (if n > f.p.max_load then bad else A.empty) (string_of_int n)
  in
  let label t = Profile.tag f.p t in
  let label_w = List.fold_left (fun a t -> max a (text_width (label t))) 0 rows in
  let tracks_cols = List.map track_column tracks in
  let col_w (nm, imgs) =
    List.fold_left (fun a i -> max a (I.width i)) (text_width nm) imgs
  in
  let core_w =
    label_w + List.fold_left (fun a c -> a + 2 + col_w c) 0 tracks_cols + 2 + 4 + 2
  in
  let other_w = w - core_w - 1 in
  let other_col =
    ( "other",
      List.map
        (fun t ->
          let here = others t in
          if (not (List.mem t (Profile.future f.p))) || other_w < 14 then
            if here = [] then I.empty
            else I.string dim (Printf.sprintf "+%d" (List.length here))
          else
            flow other_w
              (List.map (fun x -> I.string (code_attr f (code x)) (name (code x))) here))
        rows )
  in
  let columns = tracks_cols @ [ other_col; ("ECTS", List.map load rows) ] in
  let heights =
    List.mapi
      (fun r _ ->
        List.fold_left (fun a (_, imgs) -> max a (I.height (List.nth imgs r))) 1 columns)
      rows
  in
  let header =
    I.hcat
      (I.void label_w 1
      :: List.map
           (fun ((nm, _) as c) ->
             I.(void 2 1 <|> hsnap ~align:`Left (col_w c) (string bold nm)))
           columns)
  in
  let body =
    List.mapi
      (fun r t ->
        let ht = List.nth heights r in
        let cell img cw = I.vsnap ~align:`Top ht (I.hsnap ~align:`Left cw img) in
        I.hcat
          (cell (I.string dim (label t)) label_w
          :: List.map
               (fun ((_, imgs) as c) ->
                 I.(void 2 ht <|> cell (List.nth imgs r) (col_w c)))
               columns))
      rows
  in
  let unplaced =
    match f.projection.unplaced with
    | [] -> []
    | l -> [ I.string bad ("nowhere ahead: " ^ String.concat ", " (List.map name l)) ]
  in
  fit w h (I.vcat ((header :: body) @ unplaced))

(* ══ rules ══ *)
let rules f w h =
  let cells (r : Rules.t) =
    let have = Rules.have f.p f.cs r in
    let bound =
      match r.bound with
      | At_most _ -> "≤"
      | At_least _ -> ""
    in
    [
      cell r.what;
      cell ~right:true
        ~attr:(if Rules.ok f.p f.cs r then good else bad)
        (Printf.sprintf "%d/%s%d" have bound (Rules.need r));
    ]
  in
  let ws = widths (List.map cells f.w.rules) in
  let section s =
    I.vcat
      (I.string bold s
      :: List.map
           (fun r -> row ws (cells r))
           (List.filter (fun (r : Rules.t) -> r.section = s) f.w.rules))
  in
  let secs = List.map section (Rules.sections f.w.rules) in
  let beside = List.fold_left (fun a i -> a + I.width i + 3) 0 secs <= w in
  fit w h
    (if beside then I.hcat (List.concat_map (fun s -> [ s; I.void 3 1 ]) secs)
     else I.vcat (List.concat_map (fun s -> [ s; I.void 0 1 ]) secs))

(* ══ detail: the selected course ══ *)
let detail f w h =
  let x = f.selected in
  let g = f.w.prereqs in
  let where =
    match (x.choice, slot x) with
    | Out, _ -> "not chosen"
    | Took (t, Passed), _ -> "passed in " ^ Sem.to_string t
    | Took (t, Pending), _ -> "exam pending, " ^ Sem.to_string t
    | Took (t, Failed), _ -> "failed in " ^ Sem.to_string t ^ " (what-if)"
    | Want { pin = Some _; sure }, Some t ->
        Printf.sprintf "%s, pinned to %s %s"
          (if sure then "in" else "maybe")
          (Profile.tag f.p t) (Sem.to_string t)
    | Want { sure; _ }, Some t ->
        Printf.sprintf "%s, lands in %s %s"
          (if sure then "in" else "maybe")
          (Profile.tag f.p t) (Sem.to_string t)
    | Want _, None -> "chosen, but nowhere ahead can take it"
  in
  let title =
    I.hcat
      [
        I.string bold (name (code x) ^ "  " ^ x.info.name);
        I.string dim
          (Printf.sprintf "   %s · %d ECTS · counts as %s" where (ects x)
             (Category.name x.counts.id));
      ]
  in
  let interest =
    match
      (Code.Map.find_opt (code x) f.st.ratings, Rating.lifted_by g f.st.ratings (code x))
    with
    | Some o, Some (by, r) ->
        [
          I.string dim
            (Printf.sprintf "interest %s, lifted to %s by %s" (Rating.show o)
               (Rating.show r) (name by));
        ]
    | None, Some (by, r) ->
        [ I.string dim (Printf.sprintf "interest %s via %s" (Rating.show r) (name by)) ]
    | Some o, None -> [ I.string dim ("interest " ^ Rating.show o) ]
    | None, None -> []
  in
  (* prerequisites: the ones in the catalogue one by one, the rest (first year, other plans) as one item *)
  let inside (e : Prereq.edge) = List.exists (fun c -> Code.Map.mem c f.idx) e.before in
  let into = Prereq.into g (code x) in
  (* for a course that isn't placed, "met" would be vacuous: say whether something could satisfy it *)
  let available c =
    Code.Set.mem c f.w.assumed
    || (not (Code.Map.mem c f.idx))
    || Check.taken_at f.idx c <> None
  in
  let mark (e : Prereq.edge) =
    match Check.taken_at f.idx (code x) with
    | Some _ ->
        if Check.met f.idx f.w.assumed e then I.string good " ✓" else I.string bad " ✗"
    | None ->
        if List.exists available e.before then I.string good " ✓" else I.string warn " ✗"
  in
  let one (e : Prereq.edge) =
    let alt c =
      match Code.Map.find_opt c f.idx with
      | Some y ->
          I.hcat
            [
              I.string (code_attr f c) (name c);
              (match slot y with
              | Some t -> I.string dim (" " ^ Profile.short_tag f.p t)
              | None -> I.empty);
            ]
      | None -> I.string dim (name c)
    in
    let alts =
      List.map alt e.before
      |> List.concat_map (fun i -> [ I.string dim " or "; i ])
      |> List.tl
    in
    I.hcat ((I.string (kind_attr e.kind) "← " :: alts) @ [ mark e ])
  and earlier =
    match List.filter (fun e -> not (inside e)) into with
    | [] -> []
    | es ->
        [
          I.hcat
            (I.string dim
               ("← earlier: " ^ String.concat ", " (List.map Check.alternatives es))
            :: List.map mark (List.filteri (fun i _ -> i = 0) es));
        ]
  in
  let edges =
    List.map one (List.filter inside into)
    @ earlier
    @ List.map
        (fun (e : Prereq.edge) -> I.string (kind_attr e.kind) ("→ " ^ name e.after))
        (Prereq.out_of g (code x))
  in
  let h_ = health_of f (code x) in
  let issues =
    List.map
      (fun (pr : Check.problem) ->
        I.string (if pr.severity = Blocking then bad else warn) pr.text)
      (Check.of_course f.problems (code x))
    @ (match Health.explain h_ with
      | Some why -> [ I.string (if h_.level = Broken then bad else warn) why ]
      | None -> [])
    @
    match Code.Map.find_opt (code x) f.w.notes with
    | Some n -> [ I.string warn ("? " ^ n) ]
    | None -> []
  in
  let spaced = List.map (fun i -> I.(i <|> void 2 1)) in
  fit w h (I.vcat [ title; flow w (spaced (issues @ interest @ edges)) ])

(* ══ weeks: every semester's week on one page; rows autumn/spring, columns academic years ══ *)
let mini_week f t w h =
  let here = Week.of_semester f.cs t in
  let hours = Week.hours ~until:18 here in
  let col_w = max 3 ((w - 3) / 5) in
  let cell d hr =
    let es = Week.cell here d hr in
    if Week.clash es then
      let more = Printf.sprintf "+%d" (List.length es - 1) in
      let s = truncate (col_w - 1 - String.length more) (name (List.hd es).code) ^ more in
      I.hsnap ~align:`Left col_w (I.string A.(fg white ++ bg red) s)
    else
      match es with
      | [] -> I.void col_w 1
      | e :: _ ->
          let attr = if e.counted then code_attr f e.code else A.(dim ++ st italic) in
          let s = if Week.continues here d hr e then "│" else name e.code in
          I.hsnap ~align:`Left col_w (I.string attr (truncate (col_w - 1) s))
  in
  let ba, ma = Plan.split f.cs t in
  let title =
    I.hcat
      [
        I.string bold (Profile.tag f.p t ^ " " ^ Sem.to_string t);
        I.string dim (Printf.sprintf "  %d ECTS" (ba + ma));
      ]
  in
  let days =
    I.hcat
      (I.void 3 1
      :: List.map
           (fun d -> I.hsnap ~align:`Left col_w (I.string dim (Slot.day_name d)))
           Slot.days)
  in
  let rows =
    List.map
      (fun hr ->
        I.hcat
          (I.hsnap ~align:`Right 2 (I.string dim (string_of_int hr))
          :: I.void 1 1
          :: List.map (fun d -> cell d hr) Slot.days))
      hours
  in
  (* below the grid, as many clashes as fit, merged over consecutive hours *)
  let clashes = Week.clashes here in
  let merged =
    List.fold_left
      (fun acc (d, hr, codes) ->
        match acc with
        | (d', a, b, cs) :: rest when d' = d && b = hr && cs = codes ->
            (d, a, hr + 1, cs) :: rest
        | _ -> (d, hr, hr + 1, codes) :: acc)
      [] clashes
    |> List.rev
  in
  let clash_line (d, a, b, cs) =
    I.string bad
      (truncate w
         (Printf.sprintf "%s %d–%d  %s" (Slot.day_name d) a b
            (String.concat " × " (List.map name cs))))
  in
  let untimed = List.filter (fun (x : Course.t) -> counted x && x.info.slots = []) here in
  let foot =
    (if merged = [] then [ I.string good "no clashes" ] else List.map clash_line merged)
    @
    match untimed with
    | [] -> []
    | l ->
        [
          I.string dim
            (truncate w
               ("no timetable: "
               ^ String.concat ", " (List.map (fun x -> name (code x)) l)));
        ]
  in
  fit w h (I.vcat ((title :: days :: rows) @ foot))

let weeks f w h =
  let span = Profile.span f.p in
  let years = List.sort_uniq compare (List.map Sem.academic_year span) in
  let cols = max 1 (List.length years) in
  let cw = w / cols and rh = h / 2 in
  let at year season =
    List.find_opt
      (fun (t : Sem.t) -> Sem.academic_year t = year && t.season = season)
      span
  in
  let pane year season =
    match at year season with
    | Some t -> I.(mini_week f t (cw - 3) rh <|> void 3 rh)
    | None -> I.void cw rh
  in
  fit w h
    (I.vcat
       [
         I.hcat (List.map (fun y -> pane y Sem.Autumn) years);
         I.hcat (List.map (fun y -> pane y Sem.Spring) years);
       ])

(* ══ the registry: widget names -> drawing functions ══ *)
let all =
  [
    ("catalogue", catalogue);
    ("projection", projection);
    ("rules", rules);
    ("detail", detail);
    ("weeks", weeks);
  ]

let names = List.map fst all
