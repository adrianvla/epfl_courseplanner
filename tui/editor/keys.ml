(* Single source of truth for keybindings: input dispatch and help documentation
   derive from the same definitions. *)

type action = Msg of App.msg | Save | Open_page | Print | Quit
type binding = { keys : string; desc : string }
type section = { title : string; bindings : binding list }

let sections =
  [
    {
      title = "Course & Bulk";
      bindings =
        [
          { keys = "↑↓ / j k"; desc = "select course" };
          { keys = "Space"; desc = "cycle in → maybe → out" };
          { keys = "←→ / h l"; desc = "slide semester (pins)" };
          { keys = "a"; desc = "unpin (return to auto)" };
          { keys = "I / M / X"; desc = "bulk in / maybe / out visible" };
          { keys = "1-3 / + - / 0"; desc = "rate interest (1–3) / clear" };
          { keys = "G"; desc = "enter or clear a course grade (1.0–6.0)" };
          { keys = "C"; desc = "switch where course counts (incl. hors-plan)" };
          { keys = "n"; desc = "your notes on the course (several lines; also in the preview)" };
          { keys = "i"; desc = "preview: grading, summary, content" };
          { keys = "o"; desc = "open course page" };
        ];
    };
    {
      title = "Section, Blocks & Constraints";
      bindings =
        [
          { keys = "S"; desc = "choose BA / MA / Minor sections" };
          { keys = "T"; desc = "edit BA/MA timeline & merge semesters" };
          { keys = "E"; desc = "equivalences & transfers (section change / exchange)" };
          { keys = "N"; desc = "toggle course names (marquee) / codes" };
          { keys = "g"; desc = "group by block / season / semester" };
          { keys = "b"; desc = "cycle quick block filter" };
          { keys = "/"; desc = "filter expression (Tab, F1)" };
          { keys = "c"; desc = "focus editable constraints list" };
          { keys = "n / e / d"; desc = "add / edit / delete rule (in list)" };
          { keys = "Space / t / f"; desc = "on-off / hard-soft / filter bad" };
        ];
    };
    {
      title = "Layout";
      bindings =
        [
          { keys = "w"; desc = "switch layout (planner / weeks / week / constraints)" };
          { keys = "←→ / a"; desc = "week pane: other semester / follow selection" };
          { keys = "p / P"; desc = "week pane: clean view (no maybes) / print it" };
          { keys = "Tab"; desc = "focus next pane" };
          { keys = "[ ] / S-↑↓←→"; desc = "move focused pane" };
          { keys = "< >"; desc = "shrink / grow pane" };
          { keys = "f"; desc = "flip split orientation" };
        ];
    };
    {
      title = "Session";
      bindings =
        [
          { keys = "s"; desc = "save edits, sections & rules" };
          { keys = "u"; desc = "undo last edit or bulk action" };
          { keys = "F1 / ?"; desc = "toggle command help" };
          { keys = "q / Ctrl-C"; desc = "quit (twice to discard)" };
        ];
    };
  ]

let expr_edit_key : Notty.Unescape.key -> Filter_editor.action option = function
  | `Backspace, _ -> Some Backspace
  | `Delete, _ -> Some Delete
  | `Function 1, _ -> Some Help
  | `Tab, [ `Shift ] -> Some (Complete (-1))
  | `Tab, _ -> Some (Complete 1)
  | `Home, _ -> Some Home
  | `End, _ -> Some End
  | `ASCII 'U', [ `Ctrl ] -> Some Clear
  | `Arrow `Left, _ -> Some Left
  | `Arrow `Right, _ -> Some Right
  | ((`ASCII _ | `Uchar _) as c), [] -> Some (Insert (Notty.Unescape.uchar c))
  | _ -> None

let filter_key : Notty.Unescape.key -> action option = function
  | `ASCII 'C', [ `Ctrl ] -> Some Quit
  | `Enter, _ -> Some (Msg Filter_apply)
  | `Escape, _ -> Some (Msg Filter_cancel)
  | `Arrow `Up, _ -> Some (Msg Up)
  | `Arrow `Down, _ -> Some (Msg Down)
  | key -> Option.map (fun a -> Msg (App.Filter_edit a)) (expr_edit_key key)

let constraint_edit_key : Notty.Unescape.key -> action option = function
  | `ASCII 'C', [ `Ctrl ] -> Some Quit
  | `Enter, _ -> Some (Msg Rule_editor_apply)
  | `Escape, _ -> Some (Msg Rule_editor_cancel)
  | `ASCII 'T', [ `Ctrl ] -> Some (Msg Rule_editor_toggle_hard)
  | key -> Option.map (fun a -> Msg (App.Rule_editor_action a)) (expr_edit_key key)

let text_edit_key : Notty.Unescape.key -> Text_input.action option = function
  | `Backspace, _ -> Some Backspace
  | `Delete, _ -> Some Delete
  | `Home, _ -> Some Home
  | `End, _ -> Some End
  | `ASCII 'U', [ `Ctrl ] -> Some Clear
  | `Arrow `Left, _ -> Some Left
  | `Arrow `Right, _ -> Some Right
  | ((`ASCII _ | `Uchar _) as c), [] -> Some (Insert (Notty.Unescape.uchar c))
  | _ -> None

let grade_edit_key : Notty.Unescape.key -> action option = function
  | `ASCII 'C', [ `Ctrl ] -> Some Quit
  | `Enter, _ -> Some (Msg Grade_apply)
  | `Escape, _ -> Some (Msg Close_overlay)
  | `Tab, _ -> Some (Msg Grade_complete)
  | key -> Option.map (fun a -> Msg (App.Grade_edit_action a)) (text_edit_key key)

let note_edit_key : Notty.Unescape.key -> action option = function
  | `ASCII 'C', [ `Ctrl ] -> Some Quit
  | `Escape, _ | `ASCII 'S', [ `Ctrl ] -> Some (Msg Note_apply)
  | `Enter, _ -> Some (Msg (Note_edit_action Newline))
  | `Arrow `Up, _ -> Some (Msg (Note_edit_action Up))
  | `Arrow `Down, _ -> Some (Msg (Note_edit_action Down))
  | `Home, _ -> Some (Msg (Note_edit_action Line_home))
  | `End, _ -> Some (Msg (Note_edit_action Line_end))
  | key -> Option.map (fun a -> Msg (App.Note_edit_action (Edit a))) (text_edit_key key)

let equiv_edit_key (d : Equiv_ops.draft) : Notty.Unescape.key -> action option =
  match d.editing with
  | Some _ -> (
      function
      | `ASCII 'C', [ `Ctrl ] -> Some Quit
      | `Enter, _ -> Some (Msg Equiv_apply)
      | `Escape, _ -> Some (Msg Equiv_cancel_add)
      | key -> Option.map (fun a -> Msg (App.Equiv_edit_action a)) (text_edit_key key))
  | None -> (
      function
      | `ASCII 'E', _ | `Escape, _ -> Some (Msg Close_overlay)
      | `Arrow `Up, _ | `ASCII 'k', _ -> Some (Msg (Equiv_step (-1)))
      | `Arrow `Down, _ | `ASCII 'j', _ -> Some (Msg (Equiv_step 1))
      | `ASCII 'n', _ | `ASCII '+', _ -> Some (Msg Equiv_new)
      | `ASCII 'e', _ | `Enter, _ -> Some (Msg Equiv_edit_selected)
      | `ASCII 'd', _ | `Backspace, _ | `Delete, _ -> Some (Msg Equiv_delete)
      | `ASCII 'u', _ -> Some (Msg Undo)
      | `ASCII 'q', _ | `ASCII 'C', [ `Ctrl ] -> Some Quit
      | _ -> None)

let counts_picker_key : Notty.Unescape.key -> action option = function
  | `ASCII 'C', [] | `Escape, _ -> Some (Msg Close_overlay)
  | `Arrow `Up, _ | `ASCII 'k', _ -> Some (Msg (Counts_step (-1)))
  | `Arrow `Down, _ | `ASCII 'j', _ -> Some (Msg (Counts_step 1))
  | `Enter, _ | `ASCII ' ', _ -> Some (Msg Counts_apply)
  | `ASCII 'u', _ -> Some (Msg Undo)
  | `ASCII 'q', _ | `ASCII 'C', [ `Ctrl ] -> Some Quit
  | _ -> None

let program_picker_key : Notty.Unescape.key -> action option = function
  | `ASCII 'S', _ | `Escape, _ | `Enter, _ -> Some (Msg Close_overlay)
  | `ASCII 'T', _ -> Some (Msg Timeline_open)
  | `Arrow `Up, _ | `ASCII 'k', _ -> Some (Msg (Program_step (-1)))
  | `Arrow `Down, _ | `ASCII 'j', _ -> Some (Msg (Program_step 1))
  | `Arrow `Left, _ | `ASCII 'h', _ -> Some (Msg (Program_cycle (-1)))
  | `Arrow `Right, _ | `ASCII 'l', _ | `ASCII ' ', _ -> Some (Msg (Program_cycle 1))
  | `ASCII 'u', _ -> Some (Msg Undo)
  | `ASCII 'q', _ | `ASCII 'C', [ `Ctrl ] -> Some Quit
  | _ -> None

let timeline_editor_key : Notty.Unescape.key -> action option = function
  | `ASCII 'T', _ | `Escape, _ -> Some (Msg Close_overlay)
  | `ASCII 'S', _ -> Some (Msg Program_open)
  | `Arrow `Left, _ | `ASCII 'h', _ -> Some (Msg (Timeline_step (-1)))
  | `Arrow `Right, _ | `ASCII 'l', _ -> Some (Msg (Timeline_step 1))
  | `ASCII 'm', _ | `Enter, _ -> Some (Msg (Timeline_merge false))
  | `ASCII 'M', _ -> Some (Msg (Timeline_merge true))
  | `ASCII 'x', _ | `Backspace, _ | `Delete, _ -> Some (Msg Timeline_unmerge)
  | `ASCII 'p', _ -> Some (Msg Timeline_set_start)
  | `ASCII '[', _ -> Some (Msg (Timeline_shift_bachelor (-2)))
  | `ASCII ']', _ -> Some (Msg (Timeline_shift_bachelor 2))
  | `ASCII '<', _ | `ASCII ',', _ -> Some (Msg (Timeline_shift_master (-1)))
  | `ASCII '>', _ | `ASCII '.', _ -> Some (Msg (Timeline_shift_master 1))
  | `ASCII '+', _ | `ASCII '=', _ -> Some (Msg (Timeline_shift_horizon 1))
  | `ASCII '-', _ -> Some (Msg (Timeline_shift_horizon (-1)))
  | `ASCII 'r', _ -> Some (Msg Timeline_reset)
  | `ASCII 'u', _ -> Some (Msg Undo)
  | `ASCII 'q', _ | `ASCII 'C', [ `Ctrl ] -> Some Quit
  | _ -> None

let info_key : Notty.Unescape.key -> action option = function
  | `ASCII 'i', _ | `Escape, _ | `Enter, _ -> Some (Msg Close_overlay)
  | `Arrow `Up, _ | `ASCII 'k', _ -> Some (Msg (Info_scroll (-1)))
  | `Arrow `Down, _ | `ASCII 'j', _ -> Some (Msg (Info_scroll 1))
  | `Page `Up, _ -> Some (Msg (Info_scroll (-10)))
  | `Page `Down, _ | `ASCII ' ', _ -> Some (Msg (Info_scroll 10))
  | `ASCII 'o', _ -> Some Open_page
  | `ASCII 'n', _ -> Some (Msg Note_open)
  | `ASCII 'q', _ | `ASCII 'C', [ `Ctrl ] -> Some Quit
  | _ -> None

let help_key : Notty.Unescape.key -> action option = function
  | `Function 1, _ | `ASCII '?', _ | `Escape, _ | `Enter, _ -> Some (Msg Close_overlay)
  | `ASCII 'q', _ | `ASCII 'C', [ `Ctrl ] -> Some Quit
  | _ -> None

let layout_action : Notty.Unescape.key -> action option = function
  | `Tab, _ -> Some (Msg Focus_next)
  | `ASCII '[', _ | `Arrow `Left, [ `Shift ] | `Arrow `Up, [ `Shift ] ->
      Some (Msg (Swap Back))
  | `ASCII ']', _ | `Arrow `Right, [ `Shift ] | `Arrow `Down, [ `Shift ] ->
      Some (Msg (Swap Forward))
  | `ASCII '>', _ -> Some (Msg (Resize 1))
  | `ASCII '<', _ -> Some (Msg (Resize (-1)))
  | `ASCII 'f', _ -> Some (Msg Flip)
  | _ -> None

(* keys when the editable `constraints` pane is focused *)
let constraints_pane_key : Notty.Unescape.key -> action option = function
  | `Arrow `Up, [] | `ASCII 'k', _ -> Some (Msg Rule_up)
  | `Arrow `Down, [] | `ASCII 'j', _ -> Some (Msg Rule_down)
  | `ASCII 'n', _ | `ASCII '+', _ -> Some (Msg Rule_new)
  | `ASCII 'e', _ | `Enter, _ -> Some (Msg Rule_edit)
  | `ASCII ' ', _ -> Some (Msg Rule_toggle)
  | `ASCII 't', _ -> Some (Msg Rule_toggle_hard)
  | `ASCII 'd', _ | `Backspace, _ | `Delete, _ -> Some (Msg Rule_delete)
  | `ASCII 'f', _ -> Some (Msg Rule_filter_violators)
  | `Escape, _ | `ASCII 'c', _ -> Some (Msg Constraints)
  | `ASCII 'S', _ -> Some (Msg Program_open)
  | `ASCII 'T', _ -> Some (Msg Timeline_open)
  | `ASCII 'E', _ -> Some (Msg Equiv_open)
  | `ASCII 'G', _ -> Some (Msg Grade_open)
  | `ASCII 'C', [] -> Some (Msg Counts_open)
  | `ASCII 'N', _ -> Some (Msg Toggle_names)
  | `ASCII 'w', _ -> Some (Msg Next_layout)
  | `ASCII 'u', _ -> Some (Msg Undo)
  | `ASCII 's', _ -> Some Save
  | `Function 1, _ | `ASCII '?', _ -> Some (Msg Toggle_help)
  | `ASCII 'q', _ | `ASCII 'C', [ `Ctrl ] -> Some Quit
  | key -> layout_action key

(* keys when the single-semester `week` pane is focused; the rest act on the course *)
let week_pane_key : Notty.Unescape.key -> action option = function
  | `Arrow `Left, [] | `ASCII 'h', _ -> Some (Msg (Week_step (-1)))
  | `Arrow `Right, [] | `ASCII 'l', _ -> Some (Msg (Week_step 1))
  | `ASCII 'a', _ -> Some (Msg Week_follow)
  | `ASCII 'p', _ -> Some (Msg Week_clean)
  | `ASCII 'P', _ -> Some Print
  | _ -> None

let course_action : Notty.Unescape.key -> action option = function
  | `Arrow `Up, [] | `ASCII 'k', _ -> Some (Msg Up)
  | `Arrow `Down, [] | `ASCII 'j', _ -> Some (Msg Down)
  | `Arrow `Left, [] | `ASCII 'h', _ -> Some (Msg Left)
  | `Arrow `Right, [] | `ASCII 'l', _ -> Some (Msg Right)
  | `ASCII ' ', _ -> Some (Msg Cycle)
  | `ASCII 'a', _ -> Some (Msg Auto)
  | `ASCII 'I', _ -> Some (Msg Bulk_choose)
  | `ASCII 'M', _ -> Some (Msg Bulk_maybe)
  | `ASCII 'X', _ -> Some (Msg Bulk_remove)
  | `ASCII 'g', _ -> Some (Msg Cycle_grouping)
  | `ASCII 'b', _ -> Some (Msg Next_block_filter)
  | `ASCII 'S', _ -> Some (Msg Program_open)
  | `ASCII 'T', _ -> Some (Msg Timeline_open)
  | `ASCII 'E', _ -> Some (Msg Equiv_open)
  | `ASCII 'G', _ -> Some (Msg Grade_open)
  | `ASCII 'C', [] -> Some (Msg Counts_open)
  | `ASCII 'n', [] -> Some (Msg Note_open)
  | `ASCII 'N', _ -> Some (Msg Toggle_names)
  | `ASCII (('1' | '2' | '3') as d), _ ->
      Some (Msg (Rate (Some (float_of_string (String.make 1 d)))))
  | `ASCII '0', _ -> Some (Msg (Rate None))
  | `ASCII ('+' | '='), _ -> Some (Msg (Nudge 0.5))
  | `ASCII '-', _ -> Some (Msg (Nudge (-0.5)))
  | `ASCII 'u', _ -> Some (Msg Undo)
  | `ASCII 's', _ -> Some Save
  | `ASCII 'o', _ -> Some Open_page
  | `ASCII 'i', _ -> Some (Msg Info_open)
  | `ASCII 'q', _ | `ASCII 'C', [ `Ctrl ] -> Some Quit
  | `ASCII 'c', _ -> Some (Msg Constraints)
  | `ASCII '/', _ -> Some (Msg Filter_start)
  | `Function 1, _ | `ASCII '?', _ -> Some (Msg Toggle_help)
  | `ASCII 'w', _ -> Some (Msg Next_layout)
  | _ -> None

let resolve (m : App.model) (key : Notty.Unescape.key) =
  match m.overlay with
  | Some (Filter _) -> filter_key key
  | Some (Constraint_edit _) -> constraint_edit_key key
  | Some (Grade_edit _) -> grade_edit_key key
  | Some (Note_edit _) -> note_edit_key key
  | Some (Equiv_edit d) -> equiv_edit_key d key
  | Some (Counts_picker _) -> counts_picker_key key
  | Some (Program_picker _) -> program_picker_key key
  | Some (Timeline_editor _) -> timeline_editor_key key
  | Some (Info _) -> info_key key
  | Some Help -> help_key key
  | None ->
      if m.focus = "constraints" then constraints_pane_key key
      else if m.focus = "week" && week_pane_key key <> None then week_pane_key key
      else
        match key with
        | `Escape, _ -> Some (Msg Filter_clear)
        | _ -> (
            match course_action key with
            | Some _ as a -> a
            | None -> layout_action key)
