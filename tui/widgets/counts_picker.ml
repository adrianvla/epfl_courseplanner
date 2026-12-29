open Notty
open Course

(* ══ Universal "where it counts" funnel switcher (`C`) ══
   Re-routes any selected course (or equivalence) to any tree category—including
   `hors-plan` (0 degree ECTS, keeps transcript & grade)—or back to `auto`. *)
let bg = Theme.popup_bg

let level_tag = function
  | Category.Bachelor -> "BA"
  | Category.Master -> "MA"
  | Category.Extra -> "HP"

let cat_note (c : Category.t) =
  if c.level = Category.Extra then "0 degree ECTS (transcript & grade kept)"
  else
    let parts =
      (match c.target_ects with
      | Some n -> [ Printf.sprintf "target %d ECTS" n ]
      | None -> [])
      @ (if c.compensated then [ "compensated" ] else [])
      @ if c.compulsory then [ "compulsory" ] else []
    in
    String.concat " · " parts

let overlay (f : Frame.t) idx size screen =
  match f.selected with
  | None -> screen
  | Some x ->
      let cats = f.w.categories in
      let total = 1 + List.length cats in
      let idx = Cursor.clamp ~len:total idx in
      let overridden = Code.Map.find_opt (code x) f.st.categories in
      let header =
        I.hcat
          [
            Paint.code ~back:bg ~force_code:true f (code x);
            Canvas.space ~back:bg 2;
            Canvas.text ~back:bg Theme.plain (Canvas.truncate 44 x.info.name);
            Canvas.text ~back:bg Theme.dim
              (Printf.sprintf "  ·  %d ECTS  ·  currently: %s%s" (ects x)
                 (Category.name x.counts.id)
                 (if Option.is_some overridden then " (override)" else " (auto)"));
          ]
      in
      let row_cells i ~active ~current name lvl note =
        let selected = i = idx in
        let rbg = Paint.row_bg ~back:bg ~focused:true ~selected in
        let ptr, ptr_attr = Paint.pointer ~focused:true ~selected in
        let name_attr =
          if selected then Theme.accent_bold
          else if active then Theme.strong
          else Theme.plain
        in
        let badge =
          if current then Canvas.text ~back:rbg Theme.good "✓ active"
          else Canvas.text ~back:rbg Theme.dim ""
        in
        [
          Canvas.Table.text ~back:rbg ~attr:ptr_attr ptr;
          Canvas.Table.text ~back:rbg ~attr:name_attr name;
          Canvas.Table.text ~back:rbg ~attr:Theme.dim lvl;
          Canvas.Table.text ~back:rbg ~attr:Theme.dim note;
          Canvas.Table.cell badge;
        ]
      in
      let all_rows =
        row_cells 0 ~active:(overridden = None) ~current:(overridden = None) "auto" "·"
          "study plan / plan.sexp default"
        :: List.mapi
             (fun j (c : Category.t) ->
               let is_cur = Category.equal x.counts c in
               let is_ovr = overridden = Some c.id in
               row_cells (j + 1) ~active:is_ovr ~current:is_cur (Category.name c.id)
                 (level_tag c.level) (cat_note c))
             cats
      in
      let _, sh = size in
      let max_vis = max 6 (sh - 12) in
      let start =
        if total <= max_vis then 0
        else max 0 (min (total - max_vis) (idx - (max_vis / 2)))
      in
      let vis_rows =
        all_rows
        |> List.filteri (fun i _ -> i >= start && i < start + max_vis)
      in
      let ws = Canvas.Table.widths all_rows in
      let rendered =
        List.mapi
          (fun k cells ->
            let i = start + k in
            let rbg = Paint.row_bg ~back:bg ~focused:true ~selected:(i = idx) in
            Canvas.Table.row ~back:rbg ~gap:2 ws cells)
          vis_rows
      in
      let footer =
        Canvas.hjoin ~sep:(Canvas.space ~back:bg 3)
          [
            Paint.key_hint ~back:bg "↑↓" "choose category";
            Paint.key_hint ~back:bg "Enter / Space" "apply";
            Paint.key_hint ~back:bg "u" "undo";
            Paint.key_hint ~back:bg "Esc" "cancel";
          ]
      in
      let rows = [ header; I.void 0 1 ] @ rendered in
      Popup.overlay ~title:"Where Course Counts (Category / Hors-Plan)" ~footer
        ~max_width:94 size rows screen
