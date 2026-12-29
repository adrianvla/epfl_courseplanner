(* Single source of truth for keybindings: input dispatch and help documentation
   derive from the same definitions. *)

type action = Msg of App.msg | Save | Open_page | Quit
type binding = { keys : string; desc : string }
type section = { title : string; bindings : binding list }

let sections =
  [
    {
      title = "Course";
      bindings =
        [
          { keys = "↑↓ / j k"; desc = "select course" };
          { keys = "Space"; desc = "cycle in → maybe → out" };
          { keys = "←→ / h l"; desc = "slide semester (pins)" };
          { keys = "a"; desc = "unpin (return to auto)" };
          { keys = "1-3 / + -"; desc = "rate interest (1–3)" };
          { keys = "0"; desc = "clear rating" };
          { keys = "o"; desc = "open course page" };
        ];
    };
    {
      title = "Inspect & Filter";
      bindings =
        [
          { keys = "/"; desc = "filter catalogue (Tab, F1)" };
          { keys = "Esc"; desc = "close popup / clear filter" };
          { keys = "c"; desc = "solver & constraints" };
          { keys = "w"; desc = "switch layout" };
          { keys = "F1 / ?"; desc = "toggle command help" };
        ];
    };
    {
      title = "Layout";
      bindings =
        [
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
          { keys = "s"; desc = "save edits & layouts" };
          { keys = "u"; desc = "undo last edit" };
          { keys = "q / Ctrl-C"; desc = "quit (twice to discard)" };
        ];
    };
  ]

let filter_key : Notty.Unescape.key -> action option = function
  | `ASCII 'C', [ `Ctrl ] -> Some Quit
  | `Enter, _ -> Some (Msg Filter_apply)
  | `Escape, _ -> Some (Msg Filter_cancel)
  | `Backspace, _ -> Some (Msg (Filter_edit Backspace))
  | `Delete, _ -> Some (Msg (Filter_edit Delete))
  | `Function 1, _ -> Some (Msg (Filter_edit Help))
  | `Tab, [ `Shift ] -> Some (Msg (Filter_edit (Complete (-1))))
  | `Tab, _ -> Some (Msg (Filter_edit (Complete 1)))
  | `Home, _ -> Some (Msg (Filter_edit Home))
  | `End, _ -> Some (Msg (Filter_edit End))
  | `ASCII 'U', [ `Ctrl ] -> Some (Msg (Filter_edit Clear))
  | `Arrow `Left, _ -> Some (Msg (Filter_edit Left))
  | `Arrow `Right, _ -> Some (Msg (Filter_edit Right))
  | ((`ASCII _ | `Uchar _) as c), [] ->
      Some (Msg (Filter_edit (Insert (Notty.Unescape.uchar c))))
  | `Arrow `Up, _ -> Some (Msg Up)
  | `Arrow `Down, _ -> Some (Msg Down)
  | _ -> None

let help_key : Notty.Unescape.key -> action option = function
  | `Function 1, _ | `ASCII '?', _ | `Escape, _ | `Enter, _ -> Some (Msg Close_overlay)
  | `ASCII 'q', _ | `ASCII 'C', [ `Ctrl ] -> Some Quit
  | _ -> None

let course_action : Notty.Unescape.key -> action option = function
  | `Arrow `Up, [] | `ASCII 'k', _ -> Some (Msg Up)
  | `Arrow `Down, [] | `ASCII 'j', _ -> Some (Msg Down)
  | `Arrow `Left, [] | `ASCII 'h', _ -> Some (Msg Left)
  | `Arrow `Right, [] | `ASCII 'l', _ -> Some (Msg Right)
  | `ASCII ' ', _ -> Some (Msg Cycle)
  | `ASCII 'a', _ -> Some (Msg Auto)
  | `ASCII (('1' | '2' | '3') as d), _ ->
      Some (Msg (Rate (Some (float_of_string (String.make 1 d)))))
  | `ASCII '0', _ -> Some (Msg (Rate None))
  | `ASCII ('+' | '='), _ -> Some (Msg (Nudge 0.5))
  | `ASCII '-', _ -> Some (Msg (Nudge (-0.5)))
  | `ASCII 'u', _ -> Some (Msg Undo)
  | `ASCII 's', _ -> Some Save
  | `ASCII 'o', _ -> Some Open_page
  | `ASCII 'q', _ | `ASCII 'C', [ `Ctrl ] -> Some Quit
  | `ASCII 'c', _ -> Some (Msg Constraints)
  | `ASCII '/', _ -> Some (Msg Filter_start)
  | `Function 1, _ | `ASCII '?', _ -> Some (Msg Toggle_help)
  | `ASCII 'w', _ -> Some (Msg Next_layout)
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

let resolve (m : App.model) (key : Notty.Unescape.key) =
  match m.overlay with
  | Some (Filter _) -> filter_key key
  | Some Help -> help_key key
  | Some Constraints -> (
      match key with
      | `Escape, _ -> Some (Msg Close_overlay)
      | _ -> course_action key)
  | None -> (
      match key with
      | `Escape, _ -> Some (Msg Filter_clear)
      | _ -> (
          match course_action key with
          | Some _ as a -> a
          | None -> layout_action key))
