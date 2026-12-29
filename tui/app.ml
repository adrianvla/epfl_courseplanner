(* The editor's state and what keys do to it. Pure: no terminal, no files.
   You edit intent (which courses, how sure, an optional pin, ratings) and the screen layout;
   where courses land is projected. *)
open Course

type model = {
  world : World.t;
  edits : Edit.t list;
  saved : Edit.t list;  (** the log as it is on disk *)
  layouts : (string * Layout_spec.t) list;
  saved_layouts : (string * Layout_spec.t) list;
  current : int;  (** which layout is on screen *)
  focus : string;  (** the focused widget *)
  cursor : Code.t;
      (** the selected course; it follows the course when the list re-sorts *)
  top : int;  (** first visible line of the catalogue *)
  filter : string;  (** catalogue search *)
  typing : bool;  (** / was pressed: keys go to the search *)
  quitting : bool;  (** q with unsaved changes: the next q discards them *)
}

type dir = Back | Forward

type msg =
  | Up
  | Down
  | Left
  | Right
  | Auto
  | Cycle
  | Rate of float option
  | Nudge of float
  | Undo
  | Next_layout
  | Focus_next
  | Swap of dir
  | Resize of int
  | Flip
  | Search_start
  | Search_key of char
  | Search_back
  | Search_end of bool  (** true: keep the filter *)

let state m = Edit.replay m.world.initial m.edits
let project m st = World.project m.world st
let courses m = fst (project m (state m))
let layout m = snd (List.nth m.layouts m.current)
let selected m = List.find (fun x -> Code.equal (code x) m.cursor) (courses m)

(* ── the catalogue: grouped by when a course is given; chosen first, then by priority ── *)
type group = Autumn_only | Spring_only | Either | History

let group p x =
  match x.choice with
  | Took _ -> History
  | _ -> (
      let offered season =
        List.exists
          (fun (t : Sem.t) -> t.season = season && Offer.eval x.info.offer t <> Offer.No)
          (Profile.future p)
      in
      match (offered Sem.Autumn, offered Sem.Spring) with
      | true, false -> Autumn_only
      | false, true -> Spring_only
      | _ -> Either)

let groups = [ Autumn_only; Spring_only; Either; History ]

let matches filter x =
  filter = ""
  ||
  let low = String.lowercase_ascii in
  let has hay =
    let hay = low hay and needle = low filter in
    let n = String.length needle in
    let rec go i =
      i + n <= String.length hay && (String.sub hay i n = needle || go (i + 1))
    in
    go 0
  in
  has (Code.to_string (code x)) || has x.info.name

let ordered m (st : Edit.state) =
  let p = m.world.profile in
  let rank x =
    match x.choice with
    | Want { sure = true; _ } | Took _ -> 0
    | Want { sure = false; _ } -> 1
    | Out -> 2
  in
  let key x = (rank x, -.World.priority m.world st x, Code.to_string (code x)) in
  groups
  |> List.concat_map (fun gr ->
      List.filter (fun x -> group p x = gr && matches m.filter x) st.courses
      |> List.stable_sort (fun a b -> compare (key a) (key b)))

let init world edits layouts =
  let first = List.hd world.World.initial.courses in
  let m =
    {
      world;
      edits;
      saved = edits;
      layouts;
      saved_layouts = layouts;
      current = 0;
      focus = "catalogue";
      cursor = code first;
      top = 0;
      filter = "";
      typing = false;
      quitting = false;
    }
  in
  match ordered m (state m) with
  | x :: _ -> { m with cursor = code x }
  | [] -> m

(* unsaved = the logs differ in effect, or the layout changed *)
let dirty m =
  Edit.compact m.world.initial m.edits <> Edit.compact m.world.initial m.saved
  || m.layouts <> m.saved_layouts

let index_of l x =
  let rec go i = function
    | [] -> None
    | y :: rest -> if Code.equal y x then Some i else go (i + 1) rest
  in
  go 0 l

(* ←→ slides a chosen course through the semesters it could be in, and pins it there *)
let slid m x d =
  match (x.choice, slot x) with
  | Want w, Some t -> (
      let window = Schedule.window m.world.profile x in
      let rec pos i = function
        | [] -> None
        | y :: r -> if y = t then Some i else pos (i + 1) r
      in
      match pos 0 window with
      | Some i when i + d >= 0 && i + d < List.length window ->
          Some (Want { w with pin = Some (List.nth window (i + d)) })
      | _ -> None)
  | _ -> None

let unpinned x =
  match x.choice with
  | Want ({ pin = Some _; _ } as w) -> Some (Want { w with pin = None })
  | _ -> None

(* space cycles: in → maybe → out → in, and for a taken course pending → passed → failed *)
let cycled x =
  match x.choice with
  | Want { sure = true; pin } -> Want { sure = false; pin }
  | Want { sure = false; _ } -> Out
  | Out -> Want { sure = true; pin = None }
  | Took (t, Pending) -> Took (t, Passed)
  | Took (t, Passed) -> Took (t, Failed)
  | Took (t, Failed) -> Took (t, Pending)

let cycle_label x =
  match x.choice with
  | Want { sure = true; _ } -> "make it a maybe"
  | Want { sure = false; _ } -> "take it out"
  | Out -> "choose it"
  | Took (_, Pending) -> "passed"
  | Took (_, Passed) -> "failed"
  | Took (_, Failed) -> "back to pending"

let page_url x =
  match x.info.page with
  | Some slug -> Some ("https://edu.epfl.ch/coursebook/fr/" ^ slug)
  | None -> None

let with_layout m f =
  {
    m with
    layouts =
      List.mapi (fun i (n, l) -> if i = m.current then (n, f l) else (n, l)) m.layouts;
  }

let focus_next m =
  let ws = Layout_spec.widgets (layout m) in
  let rec after = function
    | a :: (b :: _ as rest) -> if a = m.focus then b else after rest
    | _ -> List.hd ws
  in
  { m with focus = (if List.mem m.focus ws then after ws else List.hd ws) }

(* after the filter changes, keep the cursor on a visible course *)
let step_to_first m =
  match ordered m (state m) with
  | [] -> m
  | xs when List.exists (fun x -> Code.equal (code x) m.cursor) xs -> m
  | x :: _ -> { m with cursor = code x }

let update m msg =
  let st = state m in
  let x = selected m in
  let push e = { m with edits = m.edits @ [ e ] } in
  let set = function
    | None -> m
    | Some choice -> push (Edit.Set (code x, choice))
  in
  let step d =
    let codes = List.map code (ordered m st) in
    match index_of codes m.cursor with
    | Some i ->
        { m with cursor = List.nth codes (max 0 (min (List.length codes - 1) (i + d))) }
    | None -> (
        match codes with
        | c :: _ -> { m with cursor = c }
        | [] -> m)
  in
  match msg with
  | Up -> step (-1)
  | Down -> step 1
  | Left -> set (slid m x (-1))
  | Right -> set (slid m x 1)
  | Auto -> set (unpinned x)
  | Cycle -> set (Some (cycled x))
  | Rate r -> push (Edit.Rate (code x, Option.map Rating.clamp r))
  | Nudge d ->
      let own = Option.value ~default:2. (Code.Map.find_opt (code x) st.ratings) in
      push (Edit.Rate (code x, Some (Rating.clamp (own +. d))))
  | Undo -> (
      match List.rev m.edits with
      | [] -> m
      | _ :: rest -> { m with edits = List.rev rest })
  | Next_layout ->
      let m = { m with current = (m.current + 1) mod List.length m.layouts } in
      if List.mem m.focus (Layout_spec.widgets (layout m)) then m else focus_next m
  | Focus_next -> focus_next m
  | Swap d -> with_layout m (Layout.swap m.focus (if d = Back then -1 else 1))
  | Resize d -> with_layout m (Layout.resize m.focus d)
  | Flip -> with_layout m (Layout.flip m.focus)
  | Search_start -> { m with typing = true; filter = "" }
  | Search_key c -> step_to_first { m with filter = m.filter ^ String.make 1 c; top = 0 }
  | Search_back ->
      let n = String.length m.filter in
      step_to_first
        { m with filter = (if n = 0 then "" else String.sub m.filter 0 (n - 1)); top = 0 }
  | Search_end keep ->
      { m with typing = false; filter = (if keep then m.filter else ""); top = 0 }
