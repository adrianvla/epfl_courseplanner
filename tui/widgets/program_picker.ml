open Notty

(* ══ in-TUI Section & Timeline Picker (S): configures active study plans (loaded
   purely from config.sexp) AND student timeline (current semester, MA1 start,
   horizon) so nothing is locked to any single student's schedule. ══ *)
let bg = Theme.popup_bg

let format_option (s : Program.section_info) =
  if s.label = s.id then s.id else Printf.sprintf "%s (%s)" s.id s.label

let option_pills ~active (options : Program.section_info list) =
  Canvas.hjoin ~sep:(Canvas.space ~back:bg 2)
    (List.map
       (fun (opt : Program.section_info) ->
         let txt = " " ^ format_option opt ^ " " in
         if opt.id = active then Canvas.text ~back:Theme.selected_bg Theme.accent_bold txt
         else Canvas.text ~back:bg Theme.dim txt)
       options)

let sem_pill ~selected (p : Profile.t) t note =
  let label =
    Printf.sprintf " ◂ %s (%s) ▸ " (Profile.tag p t) (Sem.to_string t)
  in
  let pill =
    if selected then Canvas.text ~back:Theme.selected_bg Theme.accent_bold label
    else Canvas.text ~back:bg Theme.strong label
  in
  I.(pill <|> Canvas.space ~back:bg 2 <|> Canvas.text ~back:bg Theme.dim note)

let overlay (f : Frame.t) row size screen =
  let prog = f.p.program in
  let avail = f.w.available in
  let minor_opts = avail.minors @ [ Program.{ id = "none"; label = "none" } ] in
  let minor_cur = Option.value ~default:"none" prog.minor in
  let row_cells i label value =
    let sel = i = row in
    [
      Canvas.Table.text ~back:bg ~attr:(if sel then Theme.accent_bold else Theme.dim)
        (if sel then "▸" else " ");
      Canvas.Table.text ~back:bg ~attr:(if sel then Theme.strong else Theme.dim) label;
      Canvas.Table.cell value;
    ]
  in
  let ba_sems = Sem.index f.p.master_start - Sem.index f.p.bachelor_start in
  let master_note =
    if ba_sems = 6 then "standard entry (after BA6)"
    else if ba_sems < 6 then Printf.sprintf "conditional overlap (BA%d = MA1)" (ba_sems + 1)
    else Printf.sprintf "after %d BA semesters" ba_sems
  in
  let table_rows =
    [
      row_cells 0 "Bachelor" (option_pills ~active:prog.bachelor avail.bachelors);
      row_cells 1 "Master" (option_pills ~active:prog.master avail.masters);
      row_cells 2 "Minor" (option_pills ~active:minor_cur minor_opts);
      row_cells 3 "Current sem"
        (sem_pill ~selected:(row = 3) f.p f.p.now "earlier semesters are history");
      row_cells 4 "Master start"
        (sem_pill ~selected:(row = 4) f.p f.p.master_start master_note);
      row_cells 5 "Plan horizon"
        (sem_pill ~selected:(row = 5) f.p f.p.horizon "last planned semester");
    ]
  in
  let ws = Canvas.Table.widths table_rows in
  let rendered_rows = List.map (Canvas.Table.row ~back:bg ~gap:2 ws) table_rows in
  let future_ribbon =
    Profile.future f.p |> List.map (Profile.tag f.p) |> String.concat " · "
  in
  let in_prog = List.length (List.filter (Course.in_program prog) f.cs) in
  let info =
    Canvas.text ~back:bg Theme.dim
      (Printf.sprintf "%s  ·  %d/%d courses in study plans"
         (Program.show prog) in_prog (List.length f.cs))
  in
  let timeline_preview =
    I.(
      Canvas.text ~back:bg Theme.dim "Future semesters: "
      <|> Canvas.text ~back:bg Theme.plain future_ribbon)
  in
  let footer =
    Canvas.hjoin ~sep:(Canvas.space ~back:bg 3)
      [
        Paint.key_hint ~back:bg "↑↓" "setting";
        Paint.key_hint ~back:bg "←→ / Space" "change";
        Paint.key_hint ~back:bg "Enter / Esc" "done";
      ]
  in
  let rows = rendered_rows @ [ I.void 0 1; timeline_preview; info ] in
  Popup.overlay ~title:"Section & Timeline" ~footer ~max_width:94 size rows screen
