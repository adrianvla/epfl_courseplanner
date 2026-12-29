(* Pure Notty image algebra and layout combinators.
   Single funnel for UTF-8 truncation, background fills, splitting bars, flowing text, and tables. *)
open Notty

let text_width s = I.width (I.string A.empty s)

(* cut to [w] columns on UTF-8 code-point boundaries, ending in … when truncated *)
let truncate w s =
  if w <= 0 then ""
  else if text_width s <= w then s
  else
    let rec go i cols =
      if i >= String.length s then i
      else
        let n = Uchar.utf_decode_length (String.get_utf_8_uchar s i) in
        let cw = text_width (String.sub s i n) in
        if cols + cw > w - 1 then i else go (i + n) (cols + cw)
    in
    String.sub s 0 (go 0 0) ^ "…"

(* split a UTF-8 string into (code-point slice, display width) pairs *)
let utf8_chars s =
  let len = String.length s in
  let rec go i acc =
    if i >= len then Array.of_list (List.rev acc)
    else
      let n = Uchar.utf_decode_length (String.get_utf_8_uchar s i) in
      let ch = String.sub s i n in
      go (i + n) ((ch, text_width ch) :: acc)
  in
  go 0 []

(* scrolling marquee window of invariant display width [width] at animation [tick].
   Returns [s] unchanged when it already fits; otherwise pauses briefly at index 0
   then loops seamlessly with a " · " separator. *)
let marquee ~width ~tick s =
  if width <= 0 then ""
  else if text_width s <= width then s
  else
    let chars = utf8_chars (s ^ " · ") in
    let n = Array.length chars in
    if n = 0 then ""
    else
      let dwell = 2 in
      let cycle = n + dwell in
      let phase = ((tick mod cycle) + cycle) mod cycle in
      let start = if phase < dwell then 0 else phase - dwell in
      let buf = Buffer.create (width * 2) in
      let rec fill offset cols =
        let ch, cw = chars.((start + offset) mod n) in
        if cols + cw > width then (
          if cols < width then Buffer.add_string buf (String.make (width - cols) ' ');
          Buffer.contents buf)
        else (
          Buffer.add_string buf ch;
          if cols + cw = width then Buffer.contents buf
          else fill (offset + 1) (cols + cw))
      in
      fill 0 0

let text ?(back = Theme.surface) attr s = I.string (Theme.on back attr) s
let space ?(back = Theme.surface) w = if w <= 0 then I.empty else I.char back ' ' w 1

(* exact w × h viewport, cropping overflow *)
let fit w h img =
  if w <= 0 || h <= 0 then I.empty
  else
    let cropped_w = I.hcrop 0 (max 0 (I.width img - w)) img in
    let cropped = I.vcrop 0 (max 0 (I.height cropped_w - h)) cropped_w in
    I.vsnap ~align:`Top h (I.hsnap ~align:`Left w cropped)

(* layer an image over a solid background of exact w × h *)
let pad_bg back w h img =
  if w <= 0 || h <= 0 then I.empty
  else I.(fit w h img </> char back ' ' w h)

(* single-line image painted over a continuous full-width background *)
let line_bg back w img = pad_bg back w 1 img

(* join non-empty images horizontally/vertically with an optional separator *)
let hjoin ?(sep = I.empty) imgs =
  let non_empty = List.filter (fun img -> I.width img > 0) imgs in
  let rec go = function
    | [] -> I.empty
    | [ x ] -> x
    | x :: rest -> I.(x <|> sep <|> go rest)
  in
  go non_empty

let vjoin ?(sep = I.empty) imgs =
  let non_empty = List.filter (fun img -> I.height img > 0) imgs in
  let rec go = function
    | [] -> I.empty
    | [ x ] -> x
    | x :: rest -> if I.height sep = 0 then I.(x <-> go rest) else I.(x <-> sep <-> go rest)
  in
  go non_empty

(* join as many items as fit completely within [max_w], never chopping an item in half *)
let hfit ?(sep = I.empty) max_w imgs =
  let sep_w = I.width sep in
  let rec go used acc = function
    | [] -> List.rev acc
    | img :: rest ->
        let iw = I.width img in
        if iw = 0 then go used acc rest
        else
          let need = if acc = [] then iw else sep_w + iw in
          if used + need <= max_w then go (used + need) (img :: acc) rest
          else List.rev acc
  in
  hjoin ~sep (go 0 [] imgs)

(* single-line bar with [left] flush-left and [right] flush-right; right side stays protected *)
let split_lr ?(back = Theme.surface) w left right =
  if w <= 0 then I.empty
  else
    let rw = I.width right in
    if rw >= w then line_bg back w right
    else
      let min_gap = if rw > 0 && I.width left > 0 then 2 else 0 in
      let avail = max 0 (w - rw - min_gap) in
      let left = I.hcrop 0 (max 0 (I.width left - avail)) left in
      let gap = max 0 (w - I.width left - rw) in
      line_bg back w I.(left <|> space ~back gap <|> right)

(* flow images onto wrapped lines of width [w] *)
let flow ?(gap = 1) ?(back = Theme.surface) w imgs =
  let sep = space ~back gap in
  List.fold_left
    (fun lines img ->
      if I.width img = 0 then lines
      else
        match lines with
        | line :: rest when I.width line + gap + I.width img <= w ->
            I.(line <|> sep <|> img) :: rest
        | _ -> img :: lines)
    [] imgs
  |> List.rev |> I.vcat

(* ── unified rich-image table ── *)
module Table = struct
  type cell = { img : I.t; right : bool }

  let cell ?(right = false) img = { img; right }

  let text ?(back = Theme.surface) ?(attr = Theme.plain) ?(right = false) s =
    { img = I.string (Theme.on back attr) s; right }

  let widths rows =
    let n = List.fold_left (fun k r -> max k (List.length r)) 0 rows in
    List.init n (fun i ->
        List.fold_left
          (fun w r ->
            match List.nth_opt r i with
            | Some c -> max w (I.width c.img)
            | None -> w)
          0 rows)

  let total_width ?(gap = 2) ws =
    let non_zero = List.filter (fun w -> w > 0) ws in
    List.fold_left ( + ) 0 non_zero + (gap * max 0 (List.length non_zero - 1))

  let row ?(back = Theme.surface) ?(gap = 2) ws cells =
    let one i c =
      let col_w = List.nth ws i in
      if col_w = 0 then I.empty
      else
        let pad_w = max 0 (col_w - I.width c.img) in
        let padded =
          if c.right then I.(space ~back pad_w <|> c.img)
          else I.(c.img <|> space ~back pad_w)
        in
        padded
    in
    List.mapi one cells |> hjoin ~sep:(space ~back gap)

  let render ?(back = Theme.surface) ?(gap = 2) rows =
    let ws = widths rows in
    I.vcat (List.map (row ~back ~gap ws) rows)
end
