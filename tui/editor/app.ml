(* The editor's state and what keys do to it. Pure: no terminal, no files.
   You edit intent (courses, ratings, user constraints, active sections) and screen layout;
   everything else (blocks, placements, health, tracks, rule satisfaction) is projected. *)
open Course

type draft = { editor : Filter_editor.t; previous : Code.t option; previous_top : int }

type constraint_draft = {
  index : int option;  (** None = new constraint; Some i = editing existing rule i *)
  hard : bool;
  editor : Filter_editor.t;
}

type overlay =
  | Filter of draft
  | Constraint_edit of constraint_draft
  | Program_picker of int  (** 0 = bachelor, 1 = master, 2 = minor *)
  | Help

type season_group = Autumn_only | Spring_only | Either | History
type grouping = By_block | By_season | By_semester

type section_key =
  | Block of Category.t
  | Season of season_group
  | Term of Sem.t option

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
  grouping : grouping;
  rule_cursor : int;  (** selected user constraint in the editable constraints pane *)
  filter : Filter_editor.query;
  overlay : overlay option;
  flash_on : bool;  (** pulse phase for highlighting constraint conflicts *)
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
  | Bulk_choose
  | Bulk_maybe
  | Bulk_remove
  | Cycle_grouping
  | Next_block_filter
  | Undo
  | Next_layout
  | Focus_next
  | Swap of dir
  | Resize of int
  | Flip
  | Constraints
  | Rule_up
  | Rule_down
  | Rule_new
  | Rule_edit
  | Rule_toggle
  | Rule_toggle_hard
  | Rule_delete
  | Rule_filter_violators
  | Rule_editor_action of Filter_editor.action
  | Rule_editor_toggle_hard
  | Rule_editor_apply
  | Rule_editor_cancel
  | Program_open
  | Program_step of int
  | Program_cycle of int
  | Toggle_help
  | Close_overlay
  | Filter_start
  | Filter_edit of Filter_editor.action
  | Filter_apply
  | Filter_cancel
  | Filter_clear
  | Tick

let state m = Edit.replay m.world.initial m.edits
let effective_profile m st = World.effective_profile m.world st
let project m st = World.project m.world st
let courses m = fst (project m (state m))
let layout m = snd (List.nth m.layouts m.current)
let layout_name m = fst (List.nth m.layouts m.current)

let grouping_name = function
  | By_block -> "block"
  | By_season -> "season"
  | By_semester -> "semester"

let filter_draft m =
  match m.overlay with
  | Some (Filter d) -> Some d
  | _ -> None

let selected m =
  Option.bind m.cursor (fun c ->
      List.find_opt (fun x -> Code.equal (code x) c) (courses m))

(* ── catalogue grouping: by block/category, by season, or by semester ── *)
let season_group p x =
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

let season_groups = [ Autumn_only; Spring_only; Either; History ]

let active m =
  match filter_draft m with
  | Some { editor = { parsed = Ok query; _ }; _ } -> query
  | _ -> m.filter

let grouped m (st : Edit.state) cs =
  let p = effective_profile m st in
  let idx = Plan.index cs in
  let visible = List.filter (Filter.matches ~idx p (active m).predicate) cs in
  let rank x =
    match x.choice with
    | Want { sure = true; _ } | Took _ -> 0
    | Want { sure = false; _ } -> 1
    | Out -> 2
  in
  let key x = (rank x, -.World.priority m.world st x, Code.to_string (code x)) in
  let sort xs = List.stable_sort (fun a b -> compare (key a) (key b)) xs in
  match m.grouping with
  | By_block ->
      m.world.categories
      |> List.filter_map (fun (cat : Category.t) ->
          match List.filter (fun x -> Category.equal x.counts cat) visible |> sort with
          | [] -> None
          | xs -> Some (Block cat, xs))
  | By_season ->
      season_groups
      |> List.filter_map (fun gr ->
          match List.filter (fun x -> season_group p x = gr) visible |> sort with
          | [] -> None
          | xs -> Some (Season gr, xs))
  | By_semester ->
      let terms = List.map (fun t -> Some t) (Profile.span p) @ [ None ] in
      terms
      |> List.filter_map (fun t ->
          match List.filter (fun x -> slot x = t) visible |> sort with
          | [] -> None
          | xs -> Some (Term t, xs))

let ordered m st cs = grouped m st cs |> List.concat_map snd

let visible m =
  let st = state m in
  ordered m st (fst (project m st))

let clamp_rule_cursor m =
  let n = List.length (state m).constraints in
  if n = 0 then { m with rule_cursor = 0 }
  else { m with rule_cursor = max 0 (min (n - 1) m.rule_cursor) }

let reconcile m =
  let m = clamp_rule_cursor m in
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
      grouping = By_block;
      rule_cursor = 0;
      filter = Filter_editor.empty;
      overlay = None;
      flash_on = true;
      quitting = false;
    }
  in
  reconcile m

let dirty m =
  Edit.compact m.world.initial m.edits <> Edit.compact m.world.initial m.saved
  || m.layouts <> m.saved_layouts

let index_of l x =
  let rec go i = function
    | [] -> None
    | y :: rest -> if Code.equal y x then Some i else go (i + 1) rest
  in
  go 0 l

let slid m x d =
  let p = effective_profile m (state m) in
  match (x.choice, slot x) with
  | Want w, Some t -> (
      let window = Schedule.window p x in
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

let focus_or_switch_to_constraints m =
  let ws = Layout_spec.widgets (layout m) in
  if m.focus = "constraints" then
    let target = if List.mem "catalogue" ws then "catalogue" else List.hd ws in
    { m with focus = target; overlay = None }
  else if List.mem "constraints" ws then { m with focus = "constraints"; overlay = None }
  else
    (* not on current layout (e.g. weeks): switch to the constraints layout if present *)
    let idx =
      List.mapi (fun i (_, l) -> (i, l)) m.layouts
      |> List.find_map (fun (i, l) ->
          if List.mem "constraints" (Layout_spec.widgets l) then Some i else None)
    in
    match idx with
    | Some i -> { m with current = i; focus = "constraints"; overlay = None }
    | None -> m

let cancel_filter m =
  match m.overlay with
  | Some (Filter d) -> { m with overlay = None; cursor = d.previous; top = d.previous_top }
  | _ -> m

let block_filters (w : World.t) =
  let seen = ref [] in
  let add src pred =
    if not (List.mem src !seen) then (
      seen := src :: !seen;
      Some Filter_editor.{ source = src; predicate = pred })
    else None
  in
  w.categories
  |> List.filter_map (fun (c : Category.t) ->
      let cname = Category.name c.id in
      match c.group with
      | Some g -> add g (Filter.Group g)
      | None -> (
          match Filter.strip_prefix "block-" cname with
          | Some b -> add ("block " ^ b) (Filter.Is c.id)
          | None -> add ("is " ^ cname) (Filter.Is c.id)))

let apply_bulk m f =
  let pairs =
    visible m
    |> List.filter_map (fun x ->
        match f x with
        | Some ch when ch <> x.choice -> Some (code x, ch)
        | _ -> None)
  in
  match pairs with
  | [] -> m
  | ps -> reconcile { m with edits = m.edits @ [ Edit.Batch ps ] }

let update_rules m f =
  let rules = (state m).constraints in
  let rules' = f rules in
  if rules' = rules then m
  else reconcile { m with edits = m.edits @ [ Edit.Set_constraints rules' ] }

let cycle_list d cur xs =
  match xs with
  | [] -> cur
  | _ ->
      let n = List.length xs in
      let idx =
        List.mapi (fun i v -> (i, v)) xs
        |> List.find_map (fun (i, v) -> if v = cur then Some i else None)
        |> Option.value ~default:0
      in
      List.nth xs ((idx + d + n) mod n)

let update m msg =
  match msg with
  | Tick -> { m with flash_on = not m.flash_on }
  | _ ->
      let m = { m with flash_on = true } in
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
      | Tick -> m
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
  | Bulk_choose ->
      apply_bulk m (fun x ->
          match x.choice with
          | Out | Want { sure = false; _ } -> Some (Want { sure = true; pin = None })
          | _ -> None)
  | Bulk_maybe ->
      apply_bulk m (fun x ->
          match x.choice with
          | Out -> Some (Want { sure = false; pin = None })
          | _ -> None)
  | Bulk_remove ->
      apply_bulk m (fun x ->
          match x.choice with
          | Want _ -> Some Out
          | _ -> None)
  | Cycle_grouping ->
      let grouping =
        match m.grouping with
        | By_block -> By_season
        | By_season -> By_semester
        | By_semester -> By_block
      in
      reconcile { m with grouping; top = 0 }
  | Next_block_filter ->
      let cycle = block_filters m.world @ [ Filter_editor.empty ] in
      let rec after = function
        | a :: b :: _ when a.Filter_editor.source = m.filter.source -> b
        | _ :: rest -> after rest
        | [] -> List.hd cycle
      in
      let next_f = if m.filter.source = "" then List.hd cycle else after cycle in
      reconcile { m with filter = next_f; top = 0 }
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
  | Constraints -> focus_or_switch_to_constraints m
  | Rule_up ->
      let n = List.length (state m).constraints in
      if n = 0 then m else { m with rule_cursor = max 0 (m.rule_cursor - 1) }
  | Rule_down ->
      let n = List.length (state m).constraints in
      if n = 0 then m else { m with rule_cursor = min (n - 1) (m.rule_cursor + 1) }
  | Rule_new ->
      let editor = Filter_editor.start_text "" in
      { m with overlay = Some (Constraint_edit { index = None; hard = false; editor }) }
  | Rule_edit -> (
      match List.nth_opt (state m).constraints m.rule_cursor with
      | None ->
          let editor = Filter_editor.start_text "" in
          { m with overlay = Some (Constraint_edit { index = None; hard = false; editor }) }
      | Some r ->
          let editor = Filter_editor.start_text r.source in
          {
            m with
            overlay =
              Some (Constraint_edit { index = Some m.rule_cursor; hard = r.hard; editor });
          })
  | Rule_toggle ->
      update_rules m
        (List.mapi (fun i (r : Plan_constraint.t) ->
             if i = m.rule_cursor then { r with enabled = not r.enabled } else r))
  | Rule_toggle_hard ->
      update_rules m
        (List.mapi (fun i (r : Plan_constraint.t) ->
             if i = m.rule_cursor then { r with hard = not r.hard } else r))
  | Rule_delete ->
      update_rules m (fun rs -> List.filteri (fun i _ -> i <> m.rule_cursor) rs)
  | Rule_filter_violators -> (
      let st = state m in
      let cs, proj = project m st in
      let evals = World.evaluate_constraints m.world st cs proj in
      match List.nth_opt evals m.rule_cursor with
      | None -> m
      | Some ev ->
          let source, predicate = Plan_constraint.violator_filter ev in
          if source = "" then m
          else
            let filter : Filter_editor.query = { source; predicate } in
            let ws = Layout_spec.widgets (layout m) in
            let focus = if List.mem "catalogue" ws then "catalogue" else m.focus in
            reconcile { m with filter; focus; overlay = None; top = 0 })
  | Rule_editor_action action -> (
      match m.overlay with
      | Some (Constraint_edit d) ->
          let editor = Filter_editor.update ~constraints:true m.world d.editor action in
          { m with overlay = Some (Constraint_edit { d with editor }) }
      | _ -> m)
  | Rule_editor_toggle_hard -> (
      match m.overlay with
      | Some (Constraint_edit d) ->
          { m with overlay = Some (Constraint_edit { d with hard = not d.hard }) }
      | _ -> m)
  | Rule_editor_apply -> (
      match m.overlay with
      | Some (Constraint_edit d) -> (
          let p = effective_profile m (state m) in
          match Filter_format.parse_constraint ~profile:p m.world.categories d.editor.text with
          | Error _ -> m
          | Ok spec ->
              let source = String.trim d.editor.text in
              let rule : Plan_constraint.t =
                { source; spec; hard = d.hard; enabled = true }
              in
              let m' =
                update_rules m (fun rs ->
                    match d.index with
                    | None -> rs @ [ rule ]
                    | Some idx ->
                        List.mapi
                          (fun i (r : Plan_constraint.t) ->
                            if i = idx then { rule with enabled = r.enabled } else r)
                          rs)
              in
              let rule_cursor =
                match d.index with
                | Some idx -> idx
                | None -> max 0 (List.length (state m').constraints - 1)
              in
              { m' with overlay = None; rule_cursor })
      | _ -> m)
  | Rule_editor_cancel -> { m with overlay = None }
  | Program_open ->
      {
        m with
        overlay =
          (match m.overlay with
          | Some (Program_picker _) -> None
          | _ -> Some (Program_picker 0));
      }
  | Program_step d -> (
      match m.overlay with
      | Some (Program_picker row) ->
          { m with overlay = Some (Program_picker ((row + d + 7) mod 7)) }
      | _ -> m)
  | Program_cycle d -> (
      match m.overlay with
      | Some (Program_picker row) ->
          let st = state m in
          let cur = st.program in
          let tl = st.timeline in
          let avail = m.world.available in
          let ids = List.map (fun (s : Program.section_info) -> s.id) in
          if row < 3 then
            let next_p =
              match row with
              | 0 -> { cur with bachelor = cycle_list d cur.bachelor (ids avail.bachelors) }
              | 1 -> { cur with master = cycle_list d cur.master (ids avail.masters) }
              | _ ->
                  let opts = List.map Option.some (ids avail.minors) @ [ None ] in
                  { cur with minor = cycle_list d cur.minor opts }
            in
            if next_p = cur then m else push (Edit.Set_program next_p)
          else
            let next_tl =
              match row with
              | 3 ->
                  (* Plan from BA3+ (now = BA2 = bachelor_start + 1 means BA3 is first planned) *)
                  let now' = Profile.shift_sem tl.now d in
                  let min_now = Profile.shift_sem tl.bachelor_start 1 in
                  if
                    Sem.index now' >= Sem.index min_now
                    && Sem.index now' < Sem.index tl.horizon
                  then { tl with now = now' }
                  else tl
              | 4 ->
                  let ma1' = Profile.shift_sem tl.master_start d in
                  if
                    Sem.index ma1' > Sem.index tl.bachelor_start
                    && Sem.index ma1' <= Sem.index tl.horizon
                  then { tl with master_start = ma1' }
                  else tl
              | 5 ->
                  let hor' = Profile.shift_sem tl.horizon d in
                  if Sem.index hor' > Sem.index tl.now then { tl with horizon = hor' }
                  else tl
              | _ ->
                  let presets = List.map snd Profile.merge_presets in
                  { tl with merges = cycle_list d tl.merges presets }
            in
            if next_tl = tl then m else push (Edit.Set_timeline next_tl)
      | _ -> m)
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
                 editor = Filter_editor.start_filter m.filter;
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
