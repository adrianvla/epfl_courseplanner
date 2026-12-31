(* Top-level pure TUI state machine: coordinates intent (edits), layout, focus, and overlays.
   Domain transitions live in Catalogue_view, Course_ops, Rule_ops, and Picker_ops. *)
open Course

type draft = { editor : Filter_editor.t; previous : Code.t option; previous_top : int }

type constraint_draft = Rule_ops.draft = {
  target : Line_codec.target;
  hard : bool;
  editor : Filter_editor.t;
}

type overlay =
  | Filter of draft
  | Constraint_edit of constraint_draft
  | Grade_edit of Text_input.t
  | Note_edit of Text_area.t * overlay option  (** the notes editor, and where Esc returns *)
  | Equiv_edit of Equiv_ops.draft
  | Counts_picker of int
  | Program_picker of int
  | Timeline_editor of int
  | Info of int  (** course preview, scrolled by n lines *)
  | Help

type season_group = Catalogue_view.season_group =
  | Autumn_only
  | Spring_only
  | Either
  | History

type grouping = Catalogue_view.grouping = By_block | By_season | By_semester

type section_key = Catalogue_view.section_key =
  | Block of Category.t
  | Season of season_group
  | Term of Sem.t option

type model = {
  world : World.t;
  edits : Edit.t list;
  saved : Edit.t list;
  layouts : (string * Layout_spec.t) list;
  saved_layouts : (string * Layout_spec.t) list;
  current : int;
  focus : string;
  cursor : Code.t option;
  top : int;
  grouping : grouping;
  rule_cursor : int;
  filter : Filter_editor.query;
  overlay : overlay option;
  show_names : bool;
  week_sem : Sem.t option;  (** the semester the `week` pane shows; None: follow the selection *)
  week_clean : bool;  (** the `week` pane shows only what counts, as it will be printed *)
  notice : string option;  (** a one-off message from an effect (where a page was written) *)
  tick : int;
  flash_on : bool;
  quitting : bool;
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
  | Timeline_open
  | Timeline_step of int
  | Timeline_merge of bool
  | Timeline_unmerge
  | Timeline_set_start
  | Timeline_shift_bachelor of int
  | Timeline_shift_master of int
  | Timeline_shift_horizon of int
  | Timeline_reset
  | Grade_open
  | Grade_edit_action of Text_input.action
  | Grade_complete
  | Grade_apply
  | Note_open
  | Note_edit_action of Text_area.action
  | Note_apply
  | Equiv_open
  | Equiv_step of int
  | Equiv_new
  | Equiv_edit_selected
  | Equiv_delete
  | Equiv_edit_action of Text_input.action
  | Equiv_apply
  | Equiv_cancel_add
  | Counts_open
  | Counts_step of int
  | Counts_apply
  | Toggle_names
  | Week_step of int
  | Week_follow
  | Week_clean
  | Info_open
  | Info_scroll of int
  | Toggle_help
  | Close_overlay
  | Filter_start
  | Filter_edit of Filter_editor.action
  | Filter_apply
  | Filter_cancel
  | Filter_clear
  | Tick

let grouping_name = Catalogue_view.grouping_name
let cycle_label = Course_ops.cycle_label
let page_url = Course_ops.page_url

let state m = Edit.replay m.world.initial m.edits
let effective_profile m st = World.effective_profile m.world st
let project m st = World.project m.world st
let courses m = fst (project m (state m))
let layout m = snd (List.nth m.layouts m.current)
let layout_name m = fst (List.nth m.layouts m.current)

let filter_draft m =
  match m.overlay with
  | Some (Filter d) -> Some d
  | _ -> None

let active m =
  match filter_draft m with
  | Some { editor = { parsed = Ok query; _ }; _ } -> query
  | _ -> m.filter

let grouped m st cs =
  Catalogue_view.grouped ~world:m.world ~st ~grouping:m.grouping ~query:(active m) cs

let visible m =
  let st = state m in
  Catalogue_view.ordered ~world:m.world ~st ~grouping:m.grouping ~query:(active m)
    (fst (project m st))

let selected m =
  Option.bind m.cursor (fun c ->
      List.find_opt (fun x -> Code.equal (code x) c) (courses m))

let reconcile m =
  let rule_cursor =
    Cursor.clamp ~len:(List.length (state m).constraints) m.rule_cursor
  in
  let m = { m with rule_cursor } in
  match visible m with
  | [] -> { m with cursor = None }
  | xs when List.exists (fun x -> Some (code x) = m.cursor) xs -> m
  | x :: _ -> { m with cursor = Some (code x) }

let init world edits layouts =
  reconcile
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
      show_names = false;
      week_sem = None;
      week_clean = false;
      notice = None;
      tick = 0;
      flash_on = true;
      quitting = false;
    }

let dirty m =
  Edit.compact m.world.initial m.edits <> Edit.compact m.world.initial m.saved
  || m.layouts <> m.saved_layouts

let with_layout m f =
  {
    m with
    layouts =
      List.mapi (fun i (n, l) -> if i = m.current then (n, f l) else (n, l)) m.layouts;
  }

let focus_next m =
  let ws = Layout_spec.widgets (layout m) in
  let focus =
    if List.mem m.focus ws then Cursor.cycle_in 1 m.focus ws else List.hd ws
  in
  { m with focus }

let focus_or_switch_to_constraints m =
  let ws = Layout_spec.widgets (layout m) in
  if m.focus = "constraints" then
    let focus = if List.mem "catalogue" ws then "catalogue" else List.hd ws in
    { m with focus; overlay = None }
  else if List.mem "constraints" ws then { m with focus = "constraints"; overlay = None }
  else
    let idx =
      List.mapi (fun i (_, l) -> (i, l)) m.layouts
      |> List.find_map (fun (i, l) ->
          if List.mem "constraints" (Layout_spec.widgets l) then Some i else None)
    in
    match idx with
    | Some current -> { m with current; focus = "constraints"; overlay = None }
    | None -> m

let cancel_filter m =
  match m.overlay with
  | Some (Filter d) -> { m with overlay = None; cursor = d.previous; top = d.previous_top }
  | _ -> m

let push m e = reconcile { m with edits = m.edits @ [ e ] }
let push_opt m = Option.fold ~none:m ~some:(push m)

let step_catalogue m d =
  let codes = List.map code (visible m) in
  let idx =
    Option.bind m.cursor (fun c ->
        codes
        |> List.mapi (fun i x -> (i, x))
        |> List.find_map (fun (i, x) -> if Code.equal x c then Some i else None))
  in
  match idx with
  | Some i ->
      { m with cursor = List.nth_opt codes (Cursor.step ~len:(List.length codes) d i) }
  | None -> m

let update m msg =
  match msg with
  | Tick -> { m with tick = m.tick + 1; flash_on = not m.flash_on }
  | _ -> (
      let m = { m with flash_on = true; notice = None } in
      let st = state m in
      let p = effective_profile m st in
      let on_selected f = Option.fold ~none:m ~some:f (selected m) in
      let change f =
        on_selected (fun x ->
            Option.fold ~none:m ~some:(fun ch -> push m (Edit.Set (code x, ch))) (f x))
      in
      let toggle_overlay pred mk =
        { m with overlay = (if pred m.overlay then None else Some mk) }
      in
      match msg with
      | Tick -> m
      (* catalogue navigation & course edits *)
      | Up -> step_catalogue m (-1)
      | Down -> step_catalogue m 1
      | Left -> change (fun x -> Course_ops.slid p x (-1))
      | Right -> change (fun x -> Course_ops.slid p x 1)
      | Auto -> change Course_ops.unpinned
      | Cycle ->
          on_selected (fun x ->
              let es = Course_ops.cycle_edits st (courses m) x in
              reconcile { m with edits = m.edits @ es })
      | Rate r -> on_selected (fun x -> push m (Edit.Rate (code x, Option.map Rating.clamp r)))
      | Nudge d -> on_selected (fun x -> push m (Course_ops.nudge_rating st d x))
      | Bulk_choose ->
          push_opt m
            (Course_ops.bulk_edit (visible m) (function
              | { choice = Out | Want { sure = false; _ }; _ } ->
                  Some (Want { sure = true; pin = None })
              | _ -> None))
      | Bulk_maybe ->
          push_opt m
            (Course_ops.bulk_edit (visible m) (function
              | { choice = Out; _ } -> Some (Want { sure = false; pin = None })
              | _ -> None))
      | Bulk_remove ->
          push_opt m
            (Course_ops.bulk_edit (visible m) (function
              | { choice = Want _; _ } -> Some Out
              | _ -> None))
      | Cycle_grouping ->
          reconcile { m with grouping = Catalogue_view.next_grouping m.grouping; top = 0 }
      | Next_block_filter ->
          reconcile
            { m with filter = Catalogue_view.next_block_filter m.world m.filter; top = 0 }
      | Undo -> (
          match List.rev m.edits with
          | [] -> m
          | _ :: rest -> reconcile { m with edits = List.rev rest })
      (* layout & focus *)
      | Next_layout ->
          let current = Cursor.cycle ~len:(List.length m.layouts) 1 m.current in
          let m = { m with current } in
          if List.mem m.focus (Layout_spec.widgets (layout m)) then m else focus_next m
      | Focus_next -> focus_next m
      | Swap d -> with_layout m (Layout.swap m.focus (if d = Back then -1 else 1))
      | Resize d -> with_layout m (Layout.resize m.focus d)
      | Flip -> with_layout m (Layout.flip m.focus)
      | Constraints -> focus_or_switch_to_constraints m
      (* constraints pane & editor *)
      | Rule_up ->
          { m with rule_cursor = Cursor.step ~len:(List.length st.constraints) (-1) m.rule_cursor }
      | Rule_down ->
          { m with rule_cursor = Cursor.step ~len:(List.length st.constraints) 1 m.rule_cursor }
      | Rule_new -> { m with overlay = Some (Constraint_edit (Rule_ops.open_new ())) }
      | Rule_edit ->
          {
            m with
            overlay = Some (Constraint_edit (Rule_ops.open_edit st.constraints m.rule_cursor));
          }
      | Rule_toggle -> push_opt m (Rule_ops.toggle st.constraints m.rule_cursor)
      | Rule_toggle_hard -> push_opt m (Rule_ops.toggle_hard st.constraints m.rule_cursor)
      | Rule_delete -> push_opt m (Rule_ops.delete st.constraints m.rule_cursor)
      | Rule_filter_violators -> (
          let cs, proj = project m st in
          match Rule_ops.violator_query m.world st cs proj m.rule_cursor with
          | None -> m
          | Some filter ->
              let ws = Layout_spec.widgets (layout m) in
              let focus = if List.mem "catalogue" ws then "catalogue" else m.focus in
              reconcile { m with filter; focus; overlay = None; top = 0 })
      | Rule_editor_action action -> (
          match m.overlay with
          | Some (Constraint_edit d) ->
              {
                m with
                overlay = Some (Constraint_edit (Rule_ops.update_editor m.world p d action));
              }
          | _ -> m)
      | Rule_editor_toggle_hard -> (
          match m.overlay with
          | Some (Constraint_edit d) ->
              { m with overlay = Some (Constraint_edit { d with hard = not d.hard }) }
          | _ -> m)
      | Rule_editor_apply -> (
          match m.overlay with
          | Some (Constraint_edit d) -> (
              match Rule_ops.apply_editor m.world st p d with
              | None -> m
              | Some (edit_opt, rule_cursor) ->
                  { (push_opt m edit_opt) with overlay = None; rule_cursor })
          | _ -> m)
      | Rule_editor_cancel -> { m with overlay = None }
      (* section picker & timeline editor *)
      | Program_open ->
          toggle_overlay (function Some (Program_picker _) -> true | _ -> false) (Program_picker 0)
      | Program_step d -> (
          match m.overlay with
          | Some (Program_picker row) ->
              { m with overlay = Some (Program_picker (Picker_ops.step_program d row)) }
          | _ -> m)
      | Program_cycle d -> (
          match m.overlay with
          | Some (Program_picker row) ->
              push_opt m (Picker_ops.cycle_program m.world st row d)
          | _ -> m)
      | Timeline_open ->
          toggle_overlay
            (function Some (Timeline_editor _) -> true | _ -> false)
            (Timeline_editor 0)
      | Timeline_step d -> (
          match m.overlay with
          | Some (Timeline_editor idx) ->
              { m with overlay = Some (Timeline_editor (Picker_ops.step_timeline p d idx)) }
          | _ -> m)
      | Timeline_merge same_season -> (
          match m.overlay with
          | Some (Timeline_editor idx) -> (
              match Picker_ops.merge_timeline m.world st idx ~same_season with
              | None -> m
              | Some (e, idx') -> { (push m e) with overlay = Some (Timeline_editor idx') })
          | _ -> m)
      | Timeline_unmerge -> (
          match m.overlay with
          | Some (Timeline_editor idx) -> push_opt m (Picker_ops.unmerge_timeline m.world st idx)
          | _ -> m)
      | Timeline_set_start -> (
          match m.overlay with
          | Some (Timeline_editor idx) ->
              push_opt m (Picker_ops.set_timeline_start m.world st idx)
          | _ -> m)
      | Timeline_shift_bachelor d -> push_opt m (Picker_ops.shift_bachelor st d)
      | Timeline_shift_master d -> push_opt m (Picker_ops.shift_master st d)
      | Timeline_shift_horizon d -> (
          let idx_opt =
            match m.overlay with
            | Some (Timeline_editor idx) -> Some idx
            | _ -> None
          in
          match Picker_ops.shift_horizon m.world st idx_opt d with
          | None -> m
          | Some (e, idx_opt') ->
              let m' = push m e in
              match idx_opt' with
              | Some idx' -> { m' with overlay = Some (Timeline_editor idx') }
              | None -> m')
      | Timeline_reset -> push_opt m (Picker_ops.reset_timeline m.world st)
      (* grade entry popup *)
      | Grade_open ->
          let grades = World.effective_grades st in
          let init_text =
            match selected m with
            | Some x -> Grade_ops.render (code x, Code.Map.find_opt (code x) grades)
            | None -> ""
          in
          { m with overlay = Some (Grade_edit (Text_input.of_string init_text)) }
      | Grade_edit_action action -> (
          match m.overlay with
          | Some (Grade_edit ed) ->
              { m with overlay = Some (Grade_edit (Text_input.update ed action)) }
          | _ -> m)
      | Grade_complete -> (
          match m.overlay with
          | Some (Grade_edit ed) ->
              { m with overlay = Some (Grade_edit (Grade_ops.complete_course (courses m) ed)) }
          | _ -> m)
      | Grade_apply -> (
          match m.overlay with
          | Some (Grade_edit ed) -> (
              let equiv_codes = List.map (fun (eq : Equiv.t) -> eq.code) st.equivs in
              match
                Grade_ops.parse_input ~equiv_codes ~selected:(selected m) (courses m) ed.text
              with
              | Error _ -> m
              | Ok { course; action } ->
                  let g_opt =
                    match action with
                    | Grade_set g -> Some g
                    | Grade_clear -> None
                  in
                  { (push m (Edit.Grade (code course, g_opt))) with overlay = None })
          | _ -> m)
      (* inline course note editor (`n`) *)
      | Note_open -> (
          match selected m with
          | None -> m
          | Some x ->
              let existing = Option.value ~default:"" (Code.Map.find_opt (code x) st.notes) in
              let back = match m.overlay with Some (Info _) as o -> o | _ -> None in
              { m with overlay = Some (Note_edit (Text_input.of_string existing, back)) })
      | Note_edit_action action -> (
          match m.overlay with
          | Some (Note_edit (ed, back)) ->
              { m with overlay = Some (Note_edit (Text_area.update ed action, back)) }
          | _ -> m)
      | Note_apply -> (
          match (m.overlay, selected m) with
          | Some (Note_edit (ed, back)), Some x ->
              let trimmed = String.trim ed.text in
              let note = if trimmed = "" then None else Some trimmed in
              let m = if note = Code.Map.find_opt (code x) st.notes then m else push m (Edit.Note (code x, note)) in
              { m with overlay = back }
          | _ -> { m with overlay = None })
      (* equivalences & transfers overlay *)
      | Equiv_open ->
          {
            m with
            overlay =
              (match m.overlay with
              | Some (Equiv_edit _) -> None
              | _ -> Some (Equiv_edit (Equiv_ops.open_draft st.equivs)));
          }
      | Equiv_step d -> (
          match m.overlay with
          | Some (Equiv_edit ({ editing = None; _ } as eq)) ->
              let cursor = Cursor.step ~len:(List.length st.equivs) d eq.cursor in
              { m with overlay = Some (Equiv_edit { eq with cursor }) }
          | _ -> m)
      | Equiv_new -> (
          match m.overlay with
          | Some (Equiv_edit eq) ->
              { m with overlay = Some (Equiv_edit (Equiv_ops.start New st.equivs eq)) }
          | _ -> m)
      | Equiv_edit_selected -> (
          match m.overlay with
          | Some (Equiv_edit ({ editing = None; cursor } as eq)) ->
              let target = Line_codec.target_of_cursor st.equivs cursor in
              { m with overlay = Some (Equiv_edit (Equiv_ops.start target st.equivs eq)) }
          | _ -> m)
      | Equiv_delete -> (
          match m.overlay with
          | Some (Equiv_edit ({ editing = None; cursor } as eq)) when st.equivs <> [] ->
              let eqs' = Equiv_ops.delete st.equivs cursor in
              let m' = push m (Edit.Set_equivs eqs') in
              let cursor' = Cursor.clamp ~len:(List.length eqs') cursor in
              { m' with overlay = Some (Equiv_edit { eq with cursor = cursor' }) }
          | _ -> m)
      | Equiv_edit_action action -> (
          match m.overlay with
          | Some (Equiv_edit ({ editing = Some (target, ed); _ } as eq)) ->
              let ed' = Text_input.update ed action in
              { m with overlay = Some (Equiv_edit { eq with editing = Some (target, ed') }) }
          | _ -> m)
      | Equiv_apply -> (
          match m.overlay with
          | Some (Equiv_edit { editing = Some (target, ed); _ }) -> (
              match Equiv_ops.codec.parse (p, m.world.categories, courses m) ed.text with
              | Error _ -> m
              | Ok e ->
                  let eqs', cursor = Equiv_ops.apply target st.equivs e in
                  let m' = if eqs' = st.equivs then m else push m (Edit.Set_equivs eqs') in
                  { m' with overlay = Some (Equiv_edit { cursor; editing = None }) })
          | _ -> m)
      | Equiv_cancel_add -> (
          match m.overlay with
          | Some (Equiv_edit ({ editing = Some _; _ } as eq)) when st.equivs <> [] ->
              { m with overlay = Some (Equiv_edit { eq with editing = None }) }
          | Some (Equiv_edit _) -> { m with overlay = None }
          | _ -> m)
      (* where-it-counts category switcher (`C`) *)
      | Counts_open -> (
          match (m.overlay, selected m) with
          | Some (Counts_picker _), _ -> { m with overlay = None }
          | _, None -> m
          | _, Some x ->
              let idx =
                m.world.categories
                |> List.mapi (fun i (c : Category.t) -> (i + 1, c))
                |> List.find_map (fun (i, c) ->
                    if Category.equal x.counts c then Some i else None)
                |> Option.value ~default:0
              in
              { m with overlay = Some (Counts_picker idx) })
      | Counts_step d -> (
          match m.overlay with
          | Some (Counts_picker idx) ->
              let len = 1 + List.length m.world.categories in
              { m with overlay = Some (Counts_picker (Cursor.step ~len d idx)) }
          | _ -> m)
      | Counts_apply -> (
          match (m.overlay, selected m) with
          | Some (Counts_picker idx), Some x ->
              let target =
                if idx <= 0 then None
                else
                  Option.map (fun (c : Category.t) -> c.id)
                    (List.nth_opt m.world.categories (idx - 1))
              in
              { (push m (Edit.Set_category (code x, target))) with overlay = None }
          | _ -> { m with overlay = None })
      (* help & display toggles *)
      | Toggle_names -> { m with show_names = not m.show_names; tick = 0 }
      | Week_step d ->
          let span = Profile.span p in
          let current =
            match m.week_sem with
            | Some t -> Some t
            | None -> Option.bind (selected m) Course.slot
          in
          let idx =
            Option.bind current (fun t ->
                List.mapi (fun i s -> (i, s)) span
                |> List.find_map (fun (i, s) -> if s = t then Some i else None))
          in
          let i =
            match idx with
            | Some i -> Cursor.clamp ~len:(List.length span) (i + d)
            | None -> 0
          in
          { m with week_sem = List.nth_opt span i }
      | Week_follow -> { m with week_sem = None }
      | Week_clean -> { m with week_clean = not m.week_clean }
      | Info_open -> (
          match (m.overlay, selected m) with
          | Some (Info _), _ -> { m with overlay = None }
          | _, None -> m
          | _, Some _ -> { m with overlay = Some (Info 0) })
      | Info_scroll d -> (
          match m.overlay with
          | Some (Info n) -> { m with overlay = Some (Info (max 0 (n + d))) }
          | _ -> m)
      | Toggle_help -> toggle_overlay (function Some Help -> true | _ -> false) Help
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
              let editor = Filter_editor.update ~profile:p m.world d.editor action in
              reconcile { m with overlay = Some (Filter { d with editor }); top = 0 }
          | _ -> m)
      | Filter_apply -> (
          match m.overlay with
          | Some (Filter { editor = { parsed = Ok filter; _ }; _ }) ->
              { m with filter; overlay = None }
          | _ -> m)
      | Filter_cancel -> cancel_filter m
      | Filter_clear ->
          reconcile { m with filter = Filter_editor.empty; overlay = None; top = 0 })
