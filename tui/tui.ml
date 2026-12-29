(* The editor.   dune exec tui   (data folder: ./data, or $COURSE_PLANNING_DATA)
   Elm architecture: App.update and View.draw are pure; this file holds the only effects:
   read the data folder, read keys, draw, write edits.sexp and layout.sexp on s, open a page. *)
open Notty_unix

let dir =
  match Sys.getenv_opt "COURSE_PLANNING_DATA" with
  | Some d -> d
  | None -> "data"

let path f = Filename.concat dir f

let save (m : App.model) =
  Write.save (path "edits.sexp") (Write.edits m.world.initial m.edits);
  Write.save (path "layout.sexp") (Write.layouts m.layouts);
  { m with saved = m.edits; saved_layouts = m.layouts }

let open_url url =
  let q = Filename.quote url in
  ignore (Sys.command (Printf.sprintf "(open %s || xdg-open %s) >/dev/null 2>&1" q q))

let course_key : _ -> App.msg option = function
  | `Arrow `Up, [] | `ASCII 'k', _ -> Some Up
  | `Arrow `Down, [] | `ASCII 'j', _ -> Some Down
  | `Arrow `Left, [] | `ASCII 'h', _ -> Some Left
  | `Arrow `Right, [] | `ASCII 'l', _ -> Some Right
  | `ASCII ' ', _ -> Some Cycle
  | `ASCII 'a', _ -> Some Auto
  | `ASCII (('1' | '2' | '3') as d), _ ->
      Some (Rate (Some (float_of_string (String.make 1 d))))
  | `ASCII '0', _ -> Some (Rate None)
  | `ASCII ('+' | '='), _ -> Some (Nudge 0.5)
  | `ASCII '-', _ -> Some (Nudge (-0.5))
  | `ASCII 'u', _ -> Some Undo
  | `Tab, _ -> Some Focus_next
  | `ASCII '[', _ | `Arrow `Left, [ `Shift ] | `Arrow `Up, [ `Shift ] -> Some (Swap Back)
  | `ASCII ']', _ | `Arrow `Right, [ `Shift ] | `Arrow `Down, [ `Shift ] ->
      Some (Swap Forward)
  | `ASCII '>', _ -> Some (Resize 1)
  | `ASCII '<', _ -> Some (Resize (-1))
  | `ASCII 'f', _ -> Some Flip
  | `ASCII 'w', _ -> Some Next_layout
  | `ASCII 'c', _ -> Some Constraints
  | `ASCII '/', _ -> Some Filter_start
  | `Escape, _ -> Some Filter_clear
  | _ -> None

let filter_key : Notty.Unescape.key -> App.msg option = function
  | `Enter, _ -> Some Filter_apply
  | `Escape, _ -> Some Filter_cancel
  | `Backspace, _ -> Some (Filter_edit Backspace)
  | `Delete, _ -> Some (Filter_edit Delete)
  | `Function 1, _ -> Some (Filter_edit Help)
  | `Tab, [ `Shift ] -> Some (Filter_edit (Complete (-1)))
  | `Tab, _ -> Some (Filter_edit (Complete 1))
  | `Home, _ -> Some (Filter_edit Home)
  | `End, _ -> Some (Filter_edit End)
  | `ASCII 'U', [ `Ctrl ] -> Some (Filter_edit Clear)
  | `Arrow `Left, _ -> Some (Filter_edit Left)
  | `Arrow `Right, _ -> Some (Filter_edit Right)
  | ((`ASCII _ | `Uchar _) as c), [] ->
      Some (Filter_edit (Insert (Notty.Unescape.uchar c)))
  | `Arrow `Up, _ -> Some Up
  | `Arrow `Down, _ -> Some Down
  | _ -> None

let rec loop term (m : App.model) =
  let size = Term.size term in
  let m, image = View.draw m size in
  Term.image term image;
  let next m = loop term { m with App.quitting = false } in
  match Term.event term with
  | `End -> ()
  | `Key key when Option.is_some m.draft -> (
      match filter_key key with
      | Some msg -> next (App.update m msg)
      | None -> loop term m)
  | `Key (`ASCII 'q', _) | `Key (`ASCII 'C', [ `Ctrl ]) ->
      (* with unsaved changes the first q only warns; the second one quits *)
      if App.dirty m && not m.quitting then loop term { m with quitting = true }
  | `Key (`ASCII 's', _) -> next (save m)
  | `Key (`ASCII 'o', _) ->
      Option.iter open_url (Option.bind (App.selected m) App.page_url);
      next m
  | `Key key -> (
      match course_key key with
      | Some msg -> next (App.update m msg)
      | None -> loop term m)
  | _ -> loop term m

let () =
  let world, edits, layouts =
    try Load.folder ~widgets:Widgets.names dir
    with Load.Invalid errs ->
      List.iter prerr_endline errs;
      exit 1
  in
  List.iter (fun s -> prerr_endline ("note: " ^ s)) world.warnings;
  let term = Term.create ~mouse:false () in
  Fun.protect
    ~finally:(fun () -> Term.release term)
    (fun () -> loop term (App.init world edits layouts))
