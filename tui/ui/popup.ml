(* Single modal overlay chrome shared by Filter, Constraints, and Help.
   Produces a crisp bordered floating panel that supports multi-line row blocks
   and adapts gracefully to any terminal size. *)
open Notty

let repeat s n = if n <= 0 then "" else String.concat "" (List.init n (fun _ -> s))
let is_compact (w, h) = w < 14 || h < 6

let inner_width ?(max_width = 88) ((w, _) as size) =
  if is_compact size then max 1 (min max_width w)
  else max 1 (min w max_width - 4)

(* take as many row blocks as fit within [budget] lines, cropping the last if needed *)
let take_height budget rows =
  let rec go left acc = function
    | [] -> List.rev acc
    | _ when left <= 0 -> List.rev acc
    | r :: rest ->
        let rh = max 1 (I.height r) in
        if rh <= left then go (left - rh) (r :: acc) rest
        else List.rev (Canvas.fit (max 1 (I.width r)) left r :: acc)
  in
  go budget [] rows

let overlay ~title ?subtitle ?footer ?(max_width = 88) ((w, h) as size) rows screen =
  if w <= 0 || h <= 0 then screen
  else
    let bg = Theme.popup_bg in
    let border = Theme.popup_border in
    let content_w =
      List.fold_left (fun acc r -> max acc (I.width r)) (Canvas.text_width title + 4) rows
    in
    let content_w =
      Option.fold ~none:content_w ~some:(fun f -> max content_w (I.width f)) footer
    in
    let content_w =
      Option.fold ~none:content_w ~some:(fun s -> max content_w (I.width s)) subtitle
    in
    if is_compact size then
      let cols = min max_width w in
      let fitted = take_height h rows in
      let body = I.vcat (List.map (fun r -> Canvas.pad_bg bg cols (max 1 (I.height r)) r) fitted) in
      let panel = Canvas.pad_bg bg cols (min h (max 1 (I.height body))) body in
      I.(vsnap h (hsnap w panel) </> screen)
    else
      let cols = min w (min max_width (max 36 (content_w + 6))) in
      let inner = max 1 (cols - 4) in
      let top_bar =
        let title_img = Canvas.text ~back:bg Theme.accent_bold (" " ^ title ^ " ") in
        let sub_img =
          match subtitle with
          | None -> I.empty
          | Some s -> I.(Canvas.space ~back:bg 1 <|> s <|> Canvas.space ~back:bg 1)
        in
        let left_cap = Canvas.text ~back:bg border "┌─" in
        let right_cap = Canvas.text ~back:bg border "┐" in
        let used =
          I.width left_cap + I.width title_img + I.width sub_img + I.width right_cap
        in
        if used <= cols then
          I.hcat
            [
              left_cap;
              title_img;
              Canvas.text ~back:bg border (repeat "─" (cols - used));
              sub_img;
              right_cap;
            ]
        else
          let fill_w =
            max 0 (cols - I.width left_cap - I.width title_img - I.width right_cap)
          in
          Canvas.line_bg bg cols
            (I.hcat
               [
                 left_cap;
                 title_img;
                 Canvas.text ~back:bg border (repeat "─" fill_w);
                 right_cap;
               ])
      in
      let frame_block img =
        let bh = max 1 (I.height img) in
        let bar = I.vcat (List.init bh (fun _ -> Canvas.text ~back:bg border "│")) in
        let pad = I.char bg ' ' 1 bh in
        I.hcat [ bar; pad; Canvas.pad_bg bg inner bh img; pad; bar ]
      in
      let sep_line =
        I.hcat
          [
            Canvas.text ~back:bg border "├";
            Canvas.text ~back:bg border (repeat "─" (cols - 2));
            Canvas.text ~back:bg border "┤";
          ]
      in
      let bottom_bar =
        I.hcat
          [
            Canvas.text ~back:bg border "└";
            Canvas.text ~back:bg border (repeat "─" (cols - 2));
            Canvas.text ~back:bg border "┘";
          ]
      in
      let footer_rows =
        match footer with
        | None -> []
        | Some f -> [ sep_line; frame_block f ]
      in
      let footer_h = List.fold_left (fun a r -> a + I.height r) 0 footer_rows in
      let max_body = max 1 (h - 2 - footer_h) in
      let body_rows = take_height max_body rows |> List.map frame_block in
      let panel =
        I.vcat ([ top_bar ] @ body_rows @ footer_rows @ [ bottom_bar ])
      in
      let panel = Canvas.fit cols (min h (I.height panel)) panel in
      I.(vsnap h (hsnap w panel) </> screen)
