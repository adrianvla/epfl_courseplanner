open Notty

(* ══ Equivalences & Transfers Overlay (`E`): section-change equivalences,
   forwarded GPA, and exchange/transfer credits. ══ *)
let bg = Theme.popup_bg

let draw (f : Frame.t) (d : Equiv_ops.draft) size screen =
  let inner = Popup.inner_width ~max_width:94 size in
  let eqs = f.st.equivs in
  let cur = Cursor.clamp ~len:(List.length eqs) d.cursor in
  let list_rows =
    if eqs = [] then
      [
        Canvas.text ~back:bg Theme.dim
          "No equivalences or transfers yet (e.g. section change / first-year equivalence / exchange).";
      ]
    else
      let rows =
        List.mapi
          (fun i (e : Equiv.t) ->
            let sel = i = cur && d.editing = None in
            let ptr, ptr_attr = Paint.pointer ~focused:true ~selected:sel in
            let g_str =
              match e.gpa with Some g -> Grade.show_gpa g | None -> "—"
            in
            let n_sat =
              List.length (List.filter (Filter.matches f.p e.satisfies) f.cs)
            in
            [
              Canvas.Table.text ~back:bg ~attr:ptr_attr ptr;
              Canvas.Table.text ~back:bg ~attr:Theme.accent_bold (Code.to_string e.code);
              Canvas.Table.text ~back:bg ~attr:Theme.plain (Canvas.truncate 24 e.name);
              Canvas.Table.text ~back:bg ~attr:Theme.dim (Profile.short_tag f.p e.sem);
              Canvas.Table.text ~back:bg ~attr:Theme.dim ~right:true
                (Printf.sprintf "%dcr" e.ects);
              Canvas.Table.text ~back:bg ~attr:Theme.good g_str;
              Canvas.Table.text ~back:bg ~attr:Theme.dim
                (Printf.sprintf "satisfies %s (%d)" e.satisfies_source n_sat);
            ])
          eqs
      in
      let ws = Canvas.Table.widths rows in
      List.map (Canvas.Table.row ~back:bg ~gap:2 ws) rows
  in
  let editor_rows =
    match d.editing with
    | None -> []
    | Some (target, ed) ->
        let prefix = match target with Line_codec.New -> "new: " | At _ -> "edit: " in
        let prompt = Paint.text_input ~back:bg ~prefix ~width:inner ed in
        let status =
          match Equiv_ops.parse_line ~profile:f.p f.w.categories f.cs ed.text with
          | Error msg -> Canvas.text ~back:bg Theme.warn msg
          | Ok e ->
              let n_sat =
                List.length (List.filter (Filter.matches f.p e.satisfies) f.cs)
              in
              let g_s =
                match e.gpa with Some g -> "GPA " ^ Grade.show_gpa g | None -> "ungraded"
              in
              Canvas.text ~back:bg Theme.good
                (Canvas.truncate inner
                   (Printf.sprintf "✓ %s · %d ECTS · %s · counts as %s · satisfies %d courses"
                      (Profile.short_tag f.p e.sem) e.ects g_s (Category.name e.counts) n_sat))
        in
        [ I.void 0 1; prompt; status ]
  in
  let footer =
    match d.editing with
    | Some _ ->
        Canvas.hjoin ~sep:(Canvas.space ~back:bg 3)
          [
            Paint.key_hint ~back:bg "Enter" "save";
            Paint.key_hint ~back:bg "Esc" "cancel";
          ]
    | None ->
        Canvas.hjoin ~sep:(Canvas.space ~back:bg 3)
          [
            Paint.key_hint ~back:bg "↑↓" "select";
            Paint.key_hint ~back:bg "e" "edit";
            Paint.key_hint ~back:bg "n" "new";
            Paint.key_hint ~back:bg "d" "delete";
            Paint.key_hint ~back:bg "u" "undo";
            Paint.key_hint ~back:bg "Esc" "done";
          ]
  in
  Popup.overlay ~title:"Equivalences & Transfers (Section Change / Exchange)" ~footer
    ~max_width:94 size (list_rows @ editor_rows) screen
