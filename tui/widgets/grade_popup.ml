open Notty
open Course

(* ══ Interactive Grade Entry Popup (`G`): type course code/name + grade (1.0..6.0),
   or just a grade for the selected course, with live block-average preview. ══ *)
let bg = Theme.popup_bg

let draw (f : Frame.t) (e : Text_input.t) size screen =
  let inner = Popup.inner_width ~max_width:84 size in
  let prompt = Paint.text_input ~back:bg ~prefix:"grade: " ~width:inner e in
  let equiv_codes = List.map (fun (eq : Equiv.t) -> eq.code) f.st.equivs in
  let preview_rows =
    match Grade_ops.parse_input ~equiv_codes ~selected:f.selected f.cs e.text with
    | Error msg ->
        let matches =
          let q = String.trim e.text in
          if q = "" then []
          else Grade_ops.match_course f.cs q |> List.filteri (fun i _ -> i < 5)
        in
        let hint_rows =
          List.map
            (fun x ->
              let cur_g =
                match Code.Map.find_opt (code x) f.grades with
                | Some g -> Printf.sprintf "  [%s]" (Grade.show g)
                | None -> ""
              in
              Canvas.text ~back:bg Theme.dim
                (Printf.sprintf "  %-10s %s  (%s)%s" (Code.to_string (code x))
                   (Canvas.truncate 42 x.info.name) (Category.name x.counts.id) cur_g))
            matches
        in
        Canvas.text ~back:bg Theme.warn msg :: hint_rows
    | Ok { course; action } ->
        let c = code course in
        let cur_avg = Grade.block_avg f.grades f.cs course.counts in
        let grades' =
          match action with
          | Grade_set g -> Code.Map.add c g f.grades
          | Grade_clear -> Code.Map.remove c f.grades
        in
        let next_avg = Grade.block_avg grades' f.cs course.counts in
        let next_out = Grade.outcome grades' f.cs course in
        let action_desc =
          match action with
          | Grade_clear -> Canvas.text ~back:bg Theme.dim "clear grade"
          | Grade_set g ->
              let out_s =
                match next_out with
                | Grade.Passed -> "passes"
                | Grade.Compensated -> "passes (compensated by block avg ≥ 4.0)"
                | Grade.Failed -> "fails (< 4.0, uncompensated)"
                | Grade.Ungraded -> ""
              in
              Canvas.text ~back:bg (Theme.of_grade_outcome next_out)
                (Printf.sprintf "set grade %s · %s" (Grade.show g) out_s)
        in
        let avg_line =
          let fmt = Option.fold ~none:"—" ~some:Grade.show_avg in
          Canvas.text ~back:bg Theme.dim
            (Printf.sprintf "  %s average: %s → %s%s" (Category.name course.counts.id)
               (fmt cur_avg) (fmt next_avg)
               (if course.counts.compensated then "  (compensated block)" else ""))
        in
        [
          I.hcat
            [
              Canvas.text ~back:bg Theme.accent_bold (Code.to_string c);
              Canvas.text ~back:bg Theme.plain ("  " ^ course.info.name ^ "  ·  ");
              action_desc;
            ];
          avg_line;
        ]
  in
  let footer =
    Canvas.hjoin ~sep:(Canvas.space ~back:bg 3)
      [
        Paint.key_hint ~back:bg "Enter" "save grade";
        Paint.key_hint ~back:bg "Tab" "complete course";
        Paint.key_hint ~back:bg "clear/-" "remove grade";
        Paint.key_hint ~back:bg "Esc" "cancel";
      ]
  in
  Popup.overlay ~title:"Set Grade (EPFL 1.0–6.0)" ~footer ~max_width:84 size
    (prompt :: I.void 0 1 :: preview_rows)
    screen
