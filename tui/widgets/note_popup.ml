open Notty
open Course

(* ══ Course notes (`n`, or `n` in the preview): your own free text about a course, as many
   lines as you like. Esc keeps what you wrote (u undoes it); an empty note is removed. ══ *)
let bg = Theme.popup_bg
let max_width = 90

let draw (f : Frame.t) (ed : Text_area.t) ((_, h) as size) screen =
  match f.selected with
  | None -> screen
  | Some x ->
      let inner = Popup.inner_width ~max_width size in
      let header =
        I.hcat
          [
            Paint.code ~back:bg ~force_code:true f (code x);
            Canvas.space ~back:bg 2;
            Canvas.text ~back:bg Theme.plain (Canvas.truncate (inner - 12) x.info.name);
          ]
      in
      let height = max 3 (min 16 (h - 10)) in
      let area =
        Paint.text_area ~back:bg ~placeholder:"what you know, heard, or want to remember" ~width:inner
          ~height ed
      in
      let footer =
        Canvas.hjoin ~sep:(Canvas.space ~back:bg 3)
          [
            Paint.key_hint ~back:bg "Enter" "new line";
            Paint.key_hint ~back:bg "Esc" "done";
            Paint.key_hint ~back:bg "Ctrl-U" "clear";
          ]
      in
      Popup.overlay ~title:"Notes" ~footer ~max_width size [ header; I.void 0 1; area ] screen
