open Notty
open Course

(* ══ constraints overlay: per-semester placement preview for the selected course ══ *)
let bg = Theme.popup_bg

let load_impact (f : Frame.t) (r : Placement.impact) =
  let pressure =
    if r.demand = r.before then []
    else [ Canvas.text ~back:bg Theme.dim (Printf.sprintf "%d+%d=" r.before (r.demand - r.before)) ]
  in
  let final =
    if r.after = r.demand then []
    else [ Canvas.text ~back:bg Theme.dim " → "; Paint.load ~back:bg f.p r.after ]
  in
  I.hcat (pressure @ [ Paint.load ~back:bg f.p r.demand ] @ final)

let issues_and_moves (f : Frame.t) (r : Placement.impact) =
  let missing_img (e : Prereq.edge) =
    I.hcat
      [
        Canvas.text ~back:bg Theme.bad "needs ";
        Canvas.hjoin ~sep:(Canvas.text ~back:bg Theme.dim " or ")
          (List.map (Paint.code ~back:bg f) e.before);
        Canvas.text ~back:bg Theme.bad " first";
      ]
  in
  let parts =
    (if r.uncertain then [ Canvas.text ~back:bg Theme.warn "offering uncertain" ] else [])
    @ List.map missing_img r.missing
    @ (match r.conflict with
      | None -> []
      | Some c ->
          [ I.(Canvas.text ~back:bg Theme.bad "conflict with " <|> Paint.code ~back:bg f c) ])
    @ List.map (Paint.move ~back:bg f) r.moves
  in
  Canvas.hjoin ~sep:(Canvas.space ~back:bg 2) parts

let semester_cells (f : Frame.t) (x : Course.t) t =
  let current = slot x = Some t in
  let marker = Canvas.Table.text ~back:bg ~attr:(if current then Theme.strong else Theme.dim) (if current then "●" else " ") in
  let sem_cell =
    Canvas.Table.cell
      (Paint.sem ~back:bg ~form:`Full ~attr:(if current then Theme.strong else Theme.dim) f.p t)
  in
  match restriction f.p x t with
  | Some r ->
      [
        marker;
        sem_cell;
        Canvas.Table.text ~back:bg ~attr:Theme.dim (restriction_text f.p x r);
        Canvas.Table.cell I.empty;
      ]
  | None ->
      let r = Placement.inspect f.w f.st f.cs f.projection x t in
      [
        marker;
        sem_cell;
        Canvas.Table.cell (load_impact f r);
        Canvas.Table.cell (issues_and_moves f r);
      ]

let overlay (f : Frame.t) size screen =
  let footer =
    Canvas.hjoin ~sep:(Canvas.space ~back:bg 3)
      [
        Paint.key_hint ~back:bg "↑↓" "course";
        Paint.key_hint ~back:bg "←→" "slide";
        Paint.key_hint ~back:bg "Space" "cycle";
        Paint.key_hint ~back:bg "a" "unpin";
        Paint.key_hint ~back:bg "c/Esc" "close";
      ]
  in
  match f.selected with
  | None ->
      Popup.overlay ~title:"Constraints" ~footer size
        [ Canvas.text ~back:bg Theme.dim "No course selected" ]
        screen
  | Some x ->
      let subtitle =
        let cur =
          match slot x with
          | Some t when chosen x ->
              [
                Canvas.text ~back:bg Theme.dim " · ";
                Paint.sem ~back:bg f.p t;
                Canvas.space ~back:bg 1;
                Paint.load ~back:bg f.p (Plan.sem_ects f.cs t);
              ]
          | _ -> []
        in
        I.hcat
          ([
             Paint.code ~back:bg f (code x);
             Canvas.space ~back:bg 1;
             Canvas.text ~back:bg Theme.dim (Paint.choice_mode x.choice);
           ]
          @ cur)
      in
      let header =
        I.hcat
          [
            Canvas.text ~back:bg Theme.bold x.info.name;
            Canvas.text ~back:bg Theme.dim (Printf.sprintf "  ·  %d ECTS" (ects x));
          ]
      in
      let moved_row =
        match f.latest_moves with
        | [] -> []
        | ms ->
            [
              I.hcat
                [
                  Canvas.text ~back:bg Theme.warn "Moved: ";
                  Canvas.hjoin ~sep:(Canvas.space ~back:bg 2) (List.map (Paint.move ~back:bg f) ms);
                ];
            ]
      in
      let table_rows =
        match x.choice with
        | Took _ ->
            [ Canvas.text ~back:bg Theme.dim "History is fixed — taken courses cannot be rescheduled." ]
        | _ ->
            let col_headers =
              [
                Canvas.Table.text ~back:bg " ";
                Canvas.Table.text ~back:bg ~attr:Theme.dim "Semester";
                Canvas.Table.text ~back:bg ~attr:Theme.dim "ECTS (demand → after)";
                Canvas.Table.text ~back:bg ~attr:Theme.dim "Notes & displaced";
              ]
            in
            let data = List.map (semester_cells f x) (Profile.future f.p) in
            let ws = Canvas.Table.widths (col_headers :: data) in
            Canvas.Table.row ~back:bg ws col_headers
            :: List.map (Canvas.Table.row ~back:bg ws) data
      in
      let rows = (header :: moved_row) @ (I.void 0 1 :: table_rows) in
      Popup.overlay ~title:"Constraints" ~subtitle ~footer ~max_width:104 size rows screen
