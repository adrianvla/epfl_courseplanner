(* The editor.   dune exec tui
   Elm architecture: App.update and View.draw are pure; this file holds the only effects:
   read a key, draw, write the edit log. *)
open Notty_unix

let log_path = "data/edits.ml"

let save edits =
  let oc = open_out log_path in
  output_string oc (Edit.file_contents Data.courses edits);
  close_out oc

let key_to_msg : _ -> App.msg option = function
  | `Arrow `Up, _ | `ASCII 'k', _ -> Some Up
  | `Arrow `Down, _ | `ASCII 'j', _ -> Some Down
  | `Arrow `Left, _ | `ASCII 'h', _ -> Some Left
  | `Arrow `Right, _ | `ASCII 'l', _ -> Some Right
  | `ASCII ' ', _ -> Some Toggle
  | `ASCII 'u', _ -> Some Undo
  | _ -> None

let rec loop term ~can_save m =
  let w, h = Term.size term in
  let m = View.scroll (max 1 (h - 3)) m in
  Term.image term (View.draw (w, h) ~can_save m);
  match Term.event term with
  | `End | `Key (`ASCII 'q', _) | `Key (`Escape, _) | `Key (`ASCII 'C', [ `Ctrl ]) -> ()
  | `Key key -> (
      match key_to_msg key with
      | None -> loop term ~can_save m
      | Some msg ->
          let m' = App.update m msg in
          if can_save && m'.edits != m.edits then save m'.edits;
          loop term ~can_save m')
  | _ -> loop term ~can_save m (* resize and the rest: redraw *)

let () =
  let term = Term.create ~mouse:false () in
  let can_save = Sys.file_exists log_path in
  Fun.protect
    ~finally:(fun () -> Term.release term)
    (fun () -> loop term ~can_save (App.init Edits.edits))
