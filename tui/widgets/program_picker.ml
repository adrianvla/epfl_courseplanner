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

let merge_label merges =
  match List.find_opt (fun (_, ms) -> ms = merges) Profile.merge_presets with
  | Some (lbl, _) -> lbl
  | None ->
      if merges = [] then "none (standard)"
      else String.concat ", " (List.map Profile.merge_to_string merges)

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
    if ba_sems = 6 then "standard (after BA6)"
    else if ba_sems < 6 then Printf.sprintf "overlaps BA%d" (ba_sems + 1)
    else Printf.sprintf "after %d BA semesters (e.g. BA%d)" ba_sems ba_sems
  in
  let first_planned = Sem.next f.p.now in
  let merge_pill =
    let txt = " ◂ " ^ merge_label f.p.merges ^ " ▸ " in
    let pill =
      if row = 6 then Canvas.text ~back:Theme.selected_bg Theme.accent_bold txt
      else Canvas.text ~back:bg Theme.strong txt
    in
    I.(pill <|> Canvas.space ~back:bg 2 <|> Canvas.text ~back:bg Theme.dim "Autumn/Spring preserved")
  in
  let table_rows =
    [
      row_cells 0 "Bachelor" (option_pills ~active:prog.bachelor avail.bachelors);
      row_cells 1 "Master" (option_pills ~active:prog.master avail.masters);
      row_cells 2 "Minor" (option_pills ~active:minor_cur minor_opts);
      row_cells 3 "Plan from"
        (sem_pill ~selected:(row = 3) f.p first_planned "first plannable semester (BA3+)");
      row_cells 4 "Master start"
        (sem_pill ~selected:(row = 4) f.p f.p.master_start master_note);
      row_cells 5 "Plan horizon"
        (sem_pill ~selected:(row = 5) f.p f.p.horizon "last planned semester");
      row_cells 6 "Merge sems" merge_pill;
    ]
  in
  let ws = Canvas.Table.widths table_rows in
  let rendered_rows = List.map (Canvas.Table.row ~back:bg ~gap:2 ws) table_rows in
  let ribbon =
    Profile.span f.p
    |> List.map (fun t ->
        let tag = Profile.tag f.p t in
        let s = Sem.to_string t in
        if Profile.is_future f.p t then Printf.sprintf "%s(%s)" tag s
        else Printf.sprintf "%s[%s·done]" tag s)
    |> String.concat " · "
  in
  let in_prog = List.length (List.filter (Course.in_program prog) f.cs) in
  let info =
    Canvas.text ~back:bg Theme.dim
      (Printf.sprintf "%s  ·  %d/%d courses in study plans"
         (Program.show prog) in_prog (List.length f.cs))
  in
  let timeline_preview =
    I.(
      Canvas.text ~back:bg Theme.dim "Semesters: "
      <|> Canvas.text ~back:bg Theme.plain ribbon)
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
  Popup.overlay ~title:"Section & Timeline" ~footer ~max_width:96 size rows screen
