open Notty
open Course

(* ══ Inline Course Note Editor (`n`): add, edit, or clear a course's `?` note.
   Reuses Text_input + Paint.text_input + Popup.overlay. ══ *)
let bg = Theme.popup_bg

let draw (f : Frame.t) (ed : Text_input.t) size screen =
  match f.selected with
  | None -> screen
  | Some x ->
      let inner = Popup.inner_width ~max_width:86 size in
      let header =
        I.hcat
          [
            Paint.code ~back:bg ~force_code:true f (code x);
            Canvas.space ~back:bg 2;
            Canvas.text ~back:bg Theme.plain (Canvas.truncate 52 x.info.name);
          ]
      in
      let prompt = Paint.text_input ~back:bg ~prefix:"note: " ~width:inner ed in
      let trimmed = String.trim ed.text in
      let status =
        if trimmed = "" then
          Canvas.text ~back:bg Theme.dim "Empty input clears the note (removes ?)"
        else Canvas.text ~back:bg Theme.warn ("? " ^ trimmed)
      in
      let footer =
        Canvas.hjoin ~sep:(Canvas.space ~back:bg 2)
          [
            Paint.key_hint ~back:bg "Enter" "save";
            Paint.key_hint ~back:bg "Ctrl-U" "clear";
            Paint.key_hint ~back:bg "Esc" "cancel";
          ]
      in
      Popup.overlay ~title:"Course Note (?)" ~footer ~max_width:86 size
        [ header; I.void 0 1; prompt; status ]
        screen
