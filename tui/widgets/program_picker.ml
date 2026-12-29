open Notty

(* ══ in-TUI Section Picker (`S`) and Interactive Timeline & Merge Editor (`T`) ══ *)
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

let overlay (f : Frame.t) row size screen =
  let prog = f.p.program in
  let avail = f.w.available in
  let minor_opts = avail.minors @ [ Program.{ id = "none"; label = "none" } ] in
  let minor_cur = Option.value ~default:"none" prog.minor in
  let row_cells i label value =
    let selected = i = row in
    let ptr, ptr_attr = Paint.pointer ~focused:true ~selected in
    [
      Canvas.Table.text ~back:bg ~attr:ptr_attr ptr;
      Canvas.Table.text ~back:bg ~attr:(if selected then Theme.strong else Theme.dim) label;
      Canvas.Table.cell value;
    ]
  in
  let table_rows =
    [
      row_cells 0 "Bachelor" (option_pills ~active:prog.bachelor avail.bachelors);
      row_cells 1 "Master" (option_pills ~active:prog.master avail.masters);
      row_cells 2 "Minor" (option_pills ~active:minor_cur minor_opts);
    ]
  in
  let ws = Canvas.Table.widths table_rows in
  let rendered_rows = List.map (Canvas.Table.row ~back:bg ~gap:2 ws) table_rows in
  let in_prog = List.length (List.filter (Course.in_program prog) f.cs) in
  let info =
    Canvas.text ~back:bg Theme.dim
      (Printf.sprintf "%s  ·  %d/%d courses in study plans (blocks auto-mapped)"
         (Program.show prog) in_prog (List.length f.cs))
  in
  let footer =
    Canvas.hjoin ~sep:(Canvas.space ~back:bg 3)
      [
        Paint.key_hint ~back:bg "↑↓" "level";
        Paint.key_hint ~back:bg "←→ / Space" "change section";
        Paint.key_hint ~back:bg "T" "timeline & merges";
        Paint.key_hint ~back:bg "Enter / Esc" "done";
      ]
  in
  let rows = rendered_rows @ [ I.void 0 1; info ] in
  Popup.overlay ~title:"Section & Study Plan" ~footer ~max_width:94 size rows screen

(* ── Interactive Timeline & Semester Merge Editor (`T`) ── *)
let timeline_overlay (f : Frame.t) idx size screen =
  let terms = Profile.span f.p in
  let idx = Cursor.clamp ~len:(List.length terms) idx in
  let ma_start = Profile.effective_master_start f.p in
  let sem_card i t =
    let sel = i = idx in
    let tag = Profile.tag f.p t in
    let season = Sem.to_string t ^ if Profile.is_future f.p t then "" else "·done" in
    let w = max (Canvas.text_width tag) (Canvas.text_width season) + 2 in
    let top_bg = if sel then Theme.selected_bg else bg in
    let top_attr =
      if sel then Theme.accent_bold
      else if Profile.is_future f.p t then Theme.strong
      else Theme.dim
    in
    let top =
      Canvas.line_bg top_bg w
        (I.hsnap ~align:`Middle w (Canvas.text ~back:top_bg top_attr tag))
    in
    let bot =
      Canvas.line_bg bg w
        (I.hsnap ~align:`Middle w (Canvas.text ~back:bg Theme.dim season))
    in
    let card = I.(top <-> bot) in
    if i > 0 && Sem.compare t ma_start = 0 then
      let div = I.(Canvas.text ~back:bg Theme.dim " │ " <-> Canvas.text ~back:bg Theme.dim " │ ") in
      I.(div <|> card)
    else card
  in
  let strip = Canvas.hjoin ~sep:(Canvas.space ~back:bg 1) (List.mapi sem_card terms) in
  let selected_info =
    match List.nth_opt terms idx with
    | None -> Canvas.text ~back:bg Theme.dim "No semesters"
    | Some t ->
        let tag = Profile.tag f.p t in
        let kind_s =
          if Profile.is_future f.p t then "plannable" else "history (already taken)"
        in
        let season_s = Sem.season_name t ^ " " ^ string_of_int t.year in
        let merge_hint =
          match Profile.merge_with_offset f.p t ~same_season:false with
          | Some ms ->
              let m = List.hd (List.rev ms) in
              Printf.sprintf "m: merge %s into %s"
                (Profile.stage_to_string m.from_stage)
                (Profile.stage_to_string m.into_stage)
          | None -> "m: —"
        in
        let same_hint =
          match Profile.merge_with_offset f.p t ~same_season:true with
          | Some ms ->
              let m = List.hd (List.rev ms) in
              Printf.sprintf "M: same-season %s+%s"
                (Profile.stage_to_string m.into_stage)
                (Profile.stage_to_string m.from_stage)
          | None -> "M: —"
        in
        I.vcat
          [
            I.hcat
              [
                Canvas.text ~back:bg Theme.accent_bold tag;
                Canvas.text ~back:bg Theme.dim
                  (Printf.sprintf "  (%s · %s · %d ECTS)" season_s kind_s
                     (Plan.sem_ects ~grades:f.grades f.cs t));
              ];
            Canvas.text ~back:bg Theme.plain
              (Printf.sprintf "%s   ·   %s   ·   x: unmerge" merge_hint same_hint);
          ]
  in
  let merges_line =
    let txt =
      if f.p.merges = [] then "none (standard BA1..BA6, MA1..MA4)"
      else String.concat ", " (List.map Profile.merge_to_string f.p.merges)
    in
    I.(
      Canvas.text ~back:bg Theme.dim "Active merges: "
      <|> Canvas.text ~back:bg Theme.plain txt
      <|> Canvas.text ~back:bg Theme.dim "   (Autumn/Spring seasons never change)")
  in
  let controls =
    Canvas.hjoin ~sep:(Canvas.space ~back:bg 2)
      [
        Paint.key_hint ~back:bg "p" "plan from here";
        Paint.key_hint ~back:bg "[ ]" "shift BA1";
        Paint.key_hint ~back:bg "< >" "shift MA1";
        Paint.key_hint ~back:bg "+ -" "horizon";
        Paint.key_hint ~back:bg "r" "reset";
        Paint.key_hint ~back:bg "u" "undo";
      ]
  in
  let footer =
    Canvas.hjoin ~sep:(Canvas.space ~back:bg 3)
      [
        Paint.key_hint ~back:bg "←→" "select sem";
        Paint.key_hint ~back:bg "m/M" "merge next / same-season";
        Paint.key_hint ~back:bg "x" "split";
        Paint.key_hint ~back:bg "S" "sections";
        Paint.key_hint ~back:bg "Esc" "done";
      ]
  in
  let rows = [ strip; I.void 0 1; selected_info; I.void 0 1; merges_line; controls ] in
  Popup.overlay ~title:"Timeline & Semester Merges (BA / MA)" ~footer ~max_width:96 size
    rows screen
