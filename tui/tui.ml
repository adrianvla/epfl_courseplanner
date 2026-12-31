(* The editor.   dune exec tui   (data folder: ./data, or $COURSE_PLANNING_DATA)
   Elm architecture: App.update and View.draw are pure; this file holds the only effects:
   read the data folder, read keys, draw, write edits.sexp and layout.sexp on s, open a page,
   write a printable timetable on P. *)
open Notty_unix

let dir =
  match Sys.getenv_opt "COURSE_PLANNING_DATA" with
  | Some d -> d
  | None -> "data"

let personal_dir = Load.default_personal_dir dir
let save_dir = Option.value ~default:dir personal_dir
let path f = Filename.concat save_dir f

let save (m : App.model) =
  Write.save (path "edits.sexp") (Write.edits m.world.initial m.edits);
  Write.save (path "layout.sexp") (Write.layouts m.layouts);
  { m with saved = m.edits; saved_layouts = m.layouts }

let open_url url =
  let q = Filename.quote url in
  ignore (Sys.command (Printf.sprintf "(open %s || xdg-open %s) >/dev/null 2>&1" q q))

(* the week pane's semester as a printable page in <personal folder>/print/, opened in the
   browser (print it from there); returns where it went *)
let print_week (m : App.model) =
  let f = Frame.of_model m in
  let t = Weeks.shown_sem f in
  let html = Timetable_html.render ~title:(Timetable.title f.p t) (Timetable.of_semester ~total:(Plan.sem_ects ~grades:f.grades f.cs t) f.cs t) in
  let dir = path "print" in
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  let file = Filename.concat dir (Timetable.file_stem f.p t ^ ".html") in
  Out_channel.with_open_text file (fun oc -> output_string oc html);
  open_url file;
  file

let flash_interval = 0.55
let marquee_interval = 0.32

let rec wait_event term ~pulsing ~interval =
  if Term.pending term || not pulsing then `Event (Term.event term)
  else
    let in_fd, _ = Term.fds term in
    match Unix.select [ in_fd ] [] [] interval with
    | _ :: _, _, _ -> `Event (Term.event term)
    | [], _, _ -> `Tick
    | exception Unix.Unix_error (Unix.EINTR, _, _) ->
        if Term.pending term then `Event (Term.event term)
        else wait_event term ~pulsing ~interval

let rec loop term (m : App.model) =
  let size = Term.size term in
  let m, image = View.draw m size in
  Term.image term image;
  let pulsing = Frame.should_pulse (Frame.of_model m) in
  let interval = if m.show_names then marquee_interval else flash_interval in
  let next m = loop term { m with App.quitting = false } in
  match wait_event term ~pulsing ~interval with
  | `Tick -> loop term (App.update m Tick)
  | `Event `End -> ()
  | `Event (`Key key) -> (
      match Keys.resolve m key with
      | None -> loop term m
      | Some (Msg msg) -> next (App.update m msg)
      | Some Save -> next (save m)
      | Some Print ->
          let notice =
            match print_week m with
            | file -> "printed to " ^ file
            | exception Sys_error e -> "could not print: " ^ e
          in
          next { m with notice = Some notice }
      | Some Open_page ->
          Option.iter open_url (Option.bind (App.selected m) App.page_url);
          next m
      | Some Quit ->
          (* with unsaved changes the first q only warns; the second one quits *)
          if App.dirty m && not m.quitting then loop term { m with quitting = true })
  | `Event _ -> loop term m

let () =
  let world, edits, layouts =
    try Load.folder ?personal_dir ~widgets:Widgets.names dir
    with Load.Invalid errs ->
      List.iter prerr_endline errs;
      exit 1
  in
  List.iter (fun s -> prerr_endline ("note: " ^ s)) world.warnings;
  let term = Term.create ~mouse:false () in
  Fun.protect
    ~finally:(fun () -> Term.release term)
    (fun () -> loop term (App.init world edits layouts))
