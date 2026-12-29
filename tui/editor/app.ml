(* The editor's state and what keys do to it. Pure: no terminal, no files.
   You edit intent (which courses, how sure, an optional pin, ratings) and the screen layout;
   where courses land is projected. *)
open Course

type draft = { editor : Filter_editor.t; previous : Code.t option; previous_top : int }

type overlay =
  | Filter of draft
  | Constraints
  | Help

type model = {
  world : World.t;
  edits : Edit.t list;
  saved : Edit.t list;  (** the log as it is on disk *)
  layouts : (string * Layout_spec.t) list;
  saved_layouts : (string * Layout_spec.t) list;
  current : int;  (** which layout is on screen *)
  focus : string;  (** the focused widget *)
  cursor : Code.t option;
      (** the selected course; it follows the course when the list re-sorts *)
  top : int;  (** first visible line of the catalogue *)
  filter : Filter_editor.query;
  overlay : overlay option;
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
  | Constraints
  | Toggle_help
  | Close_overlay
  | Filter_start
  | Filter_edit of Filter_editor.action
  | Filter_apply
  | Filter_cancel
  | Filter_clear

let state m = Edit.replay m.world.initial m.edits
let project m st = World.project m.world st
let courses m = fst (project m (state m))
let layout m = snd (List.nth m.layouts m.current)
let layout_name m = fst (List.nth m.layouts m.current)

let filter_draft m =
  match m.overlay with
  | Some (Filter d) -> Some d
  | _ -> None

let selected m =
  Option.bind m.cursor (fun c ->
      List.find_opt (fun x -> Code.equal (code x) c) (courses m))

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

let active m =
  match filter_draft m with
  | Some { editor = { parsed = Ok query; _ }; _ } -> query
  | _ -> m.filter

let matches m = Filter.matches m.world.profile (active m).predicate

(* single projection of grouped, filtered, priority-sorted catalogue sections *)
let grouped m (st : Edit.state) cs =
  let visible = List.filter (matches m) cs in
  let p = m.world.profile in
  let rank x =
    match x.choice with
    | Want { sure = true; _ } | Took _ -> 0
    | Want { sure = false; _ } -> 1
    | Out -> 2
  in
  let key x = (rank x, -.World.priority m.world st x, Code.to_string (code x)) in
  groups
  |> List.filter_map (fun gr ->
      match
        List.filter (fun x -> group p x = gr) visible
        |> List.stable_sort (fun a b -> compare (key a) (key b))
      with
      | [] -> None
      | xs -> Some (gr, xs))

let ordered m st cs = grouped m st cs |> List.concat_map snd

let visible m =
  let st = state m in
  ordered m st (fst (project m st))

let reconcile m =
  match visible m with
  | [] -> { m with cursor = None }
  | xs when List.exists (fun x -> Some (code x) = m.cursor) xs -> m
  | x :: _ -> { m with cursor = Some (code x) }

let init world edits layouts =
  let m =
    {
      world;
      edits;
      saved = edits;
      layouts;
      saved_layouts = layouts;
      current = 0;
      focus = "catalogue";
      cursor = None;
      top = 0;
      filter = Filter_editor.empty;
      overlay = None;
      quitting = false;
    }
  in
  reconcile m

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
  | Want { sure = true; _ } -> "maybe"
  | Want { sure = false; _ } -> "remove"
  | Out -> "choose"
  | Took (_, Pending) -> "passed"
  | Took (_, Passed) -> "failed"
  | Took (_, Failed) -> "pending"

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

let cancel_filter m =
  match m.overlay with
  | Some (Filter d) -> { m with overlay = None; cursor = d.previous; top = d.previous_top }
  | _ -> m

let update m msg =
  let push e = reconcile { m with edits = m.edits @ [ e ] } in
  let step d =
    let codes = List.map code (visible m) in
    match Option.bind m.cursor (index_of codes) with
    | Some i ->
        {
          m with
          cursor = List.nth_opt codes (max 0 (min (List.length codes - 1) (i + d)));
        }
    | None -> m
  in
  let on_selected f = Option.fold ~none:m ~some:f (selected m) in
  let change f =
    on_selected (fun x ->
        Option.fold ~none:m ~some:(fun choice -> push (Edit.Set (code x, choice))) (f x))
  in
  match msg with
  | Up -> step (-1)
  | Down -> step 1
  | Left -> change (fun x -> slid m x (-1))
  | Right -> change (fun x -> slid m x 1)
  | Auto -> change unpinned
  | Cycle -> change (fun x -> Some (cycled x))
  | Rate r -> on_selected (fun x -> push (Edit.Rate (code x, Option.map Rating.clamp r)))
  | Nudge d ->
      on_selected (fun x ->
          let own =
            Option.value ~default:2. (Code.Map.find_opt (code x) (state m).ratings)
          in
          push (Edit.Rate (code x, Some (Rating.clamp (own +. d)))))
  | Undo -> (
      match List.rev m.edits with
      | [] -> m
      | _ :: rest -> reconcile { m with edits = List.rev rest })
  | Next_layout ->
      let m = { m with current = (m.current + 1) mod List.length m.layouts } in
      if List.mem m.focus (Layout_spec.widgets (layout m)) then m else focus_next m
  | Focus_next -> focus_next m
  | Swap d -> with_layout m (Layout.swap m.focus (if d = Back then -1 else 1))
  | Resize d -> with_layout m (Layout.resize m.focus d)
  | Flip -> with_layout m (Layout.flip m.focus)
  | Constraints ->
      {
        m with
        overlay =
          (match m.overlay with
          | Some Constraints -> None
          | _ -> Some Constraints);
      }
  | Toggle_help ->
      {
        m with
        overlay =
          (match m.overlay with
          | Some Help -> None
          | _ -> Some Help);
      }
  | Close_overlay -> (
      match m.overlay with
      | Some (Filter _) -> cancel_filter m
      | Some _ -> { m with overlay = None }
      | None -> m)
  | Filter_start ->
      {
        m with
        overlay =
          Some
            (Filter
               {
                 editor = Filter_editor.start m.filter;
                 previous = m.cursor;
                 previous_top = m.top;
               });
      }
  | Filter_edit action -> (
      match m.overlay with
      | Some (Filter d) ->
          let editor = Filter_editor.update m.world d.editor action in
          reconcile { m with overlay = Some (Filter { d with editor }); top = 0 }
      | _ -> m)
  | Filter_apply -> (
      match m.overlay with
      | Some (Filter { editor = { parsed = Ok filter; _ }; _ }) ->
          { m with filter; overlay = None }
      | _ -> m)
  | Filter_cancel -> cancel_filter m
  | Filter_clear ->
      reconcile { m with filter = Filter_editor.empty; overlay = None; top = 0 }
