open Notty
open Course

(* ══ Course preview (`i`): what the course book says, without leaving the terminal.
   Grading first (the typed parts, as bars; the raw text below them, since extraction
   can miss things), then the summary and content. Lines are built once and scrolled. ══ *)
let bg = Theme.popup_bg
let line attr s = Canvas.text ~back:bg attr s
let blank = I.void 0 1

(* greedy word wrap to [w] columns, keeping the text's own line breaks *)
let wrap w text =
  String.split_on_char '\n' text
  |> List.concat_map (fun para ->
      let words = String.split_on_char ' ' para |> List.filter (( <> ) "") in
      let flush cur acc = if cur = "" then acc else cur :: acc in
      let cur, acc =
        List.fold_left
          (fun (cur, acc) word ->
            let word = Canvas.truncate w word in
            if cur = "" then (word, acc)
            else if Canvas.text_width cur + 1 + Canvas.text_width word <= w then
              (cur ^ " " ^ word, acc)
            else (word, cur :: acc))
          ("", []) words
      in
      List.rev (flush cur acc))

(* one colour per graded part, in order; text stays black on every fill *)
let palette =
  A.[ bg lightblue; bg green; bg magenta; bg yellow; bg cyan; bg lightred; bg white ]

let fill i = A.(fg black ++ List.nth palette (i mod List.length palette))

let pad w s =
  let s = Canvas.truncate w s in
  s ^ String.make (max 0 (w - Canvas.text_width s)) ' '

(* widths proportional to weights, summing exactly to [total] *)
let split total weights =
  let sum = List.fold_left ( + ) 0 weights in
  let raw = List.map (fun w -> total * w / max 1 sum) weights in
  let rest = total - List.fold_left ( + ) 0 raw in
  List.mapi (fun i w -> if i = 0 then w + rest else w) raw

(* parts that add up to the whole grade: one bar, one coloured section per part *)
let stacked width (parts : (Assessment.kind * int) list) =
  let widths = split width (List.map snd parts) in
  let label k w = Printf.sprintf "%s %d%%" (Assessment.kind_name k) w in
  let section i ((k, w), cw) =
    let text = if Canvas.text_width (label k w) + 1 <= cw then " " ^ label k w else "" in
    line (fill i) (pad cw text)
  in
  let legend =
    List.mapi
      (fun i (k, w) -> I.(line (fill i) "  " <|> line Theme.plain (" " ^ label k w)))
      parts
  in
  let all_labelled =
    List.for_all2 (fun (k, w) cw -> Canvas.text_width (label k w) + 1 <= cw) parts widths
  in
  (* a legend only when some section was too narrow for its own label *)
  I.hcat (List.mapi section (List.combine parts widths))
  :: (if all_labelled then [] else [ Canvas.hjoin ~sep:(Canvas.space ~back:bg 3) legend ])

(* parts that don't add up to 100%: one row each, a bar against the whole grade *)
let rows inner (parts : (Assessment.kind * int) list) =
  let label_w = List.fold_left (fun m (k, _) -> max m (String.length (Assessment.kind_name k))) 0 parts in
  let bar_w = max 10 (min 40 (inner - label_w - 8)) in
  List.mapi
    (fun i (k, w) ->
      let filled = bar_w * w / 100 in
      I.hcat
        [
          I.hsnap ~align:`Left (label_w + 2) (line Theme.plain (Assessment.kind_name k));
          line (fill i) (String.make filled ' ');
          line A.(bg (gray 4)) (String.make (bar_w - filled) ' ');
          line Theme.strong (Printf.sprintf " %3d%%" w);
        ])
    parts

let grading inner (a : Assessment.t option) =
  match a with
  | None -> [ line Theme.dim "Not in the course book." ]
  | Some a ->
      let exam =
        match a.exam with
        | Some e -> [ line Theme.plain (String.capitalize_ascii (Assessment.show_exam e)) ]
        | None -> []
      in
      let weighted =
        List.filter_map (fun (p : Assessment.part) -> Option.map (fun w -> (p.kind, w)) p.weight) a.parts
      in
      let unweighted =
        List.filter_map (fun (p : Assessment.part) -> if p.weight = None then Some p.kind else None) a.parts
      in
      let bars =
        if weighted = [] then []
        else if List.fold_left (fun s (_, w) -> s + w) 0 weighted = 100 then
          stacked (min inner 72) weighted
        else rows inner weighted
      in
      let others =
        match unweighted with
        | [] -> []
        | ks ->
            [
              I.hcat
                [
                  line Theme.plain (String.concat ", " (List.map Assessment.kind_name ks));
                  line Theme.dim (if weighted = [] then "  (weights not stated)" else "  (weight not stated)");
                ];
            ]
      in
      (* the course book's own words, unless the bar already says all of it *)
      let whole = unweighted = [] && List.fold_left (fun s (_, w) -> s + w) 0 weighted = 100 in
      let raw_lines = List.length (String.split_on_char '\n' (String.trim a.text)) in
      let raw =
        if a.text = "" || (whole && raw_lines <= List.length weighted) then []
        else blank :: line Theme.dim "From the course book:" :: List.map (line Theme.dim) (wrap inner a.text)
      in
      exam @ bars @ others @ raw

(* course-book prose: a short line without a full stop is a list item; longer lines are
   paragraphs, separated by a blank line so a block of text doesn't run together *)
let prose inner text =
  let item l = String.length l < 90 && not (String.ends_with ~suffix:"." l) in
  let lines = String.split_on_char '\n' text |> List.map String.trim |> List.filter (( <> ) "") in
  let n_items = List.length (List.filter item lines) in
  let render (prev, acc) l =
    let kind = if n_items >= 2 && item l && not (String.ends_with ~suffix:":" l) then `Item else `Para in
    let imgs =
      match kind with
      | `Item -> (
          match wrap (inner - 4) l with
          | first :: rest ->
              I.(line Theme.accent "  • " <|> line Theme.plain first)
              :: List.map (fun s -> I.(void 4 1 <|> line Theme.plain s)) rest
          | [] -> [])
      | `Para -> List.map (line Theme.plain) (wrap inner l)
    in
    let gap = match (prev, kind) with Some `Para, _ | Some `Item, `Para -> [ blank ] | _ -> [] in
    (Some kind, acc @ gap @ imgs)
  in
  snd (List.fold_left render (None, []) lines)

(* your own notes, line breaks kept as you typed them *)
let notes inner text =
  Note_text.lines text
  |> List.concat_map (fun l -> if String.trim l = "" then [ blank ] else List.map (line Theme.plain) (wrap inner l))

let lines ?note inner (x : Course.t) =
  let heading s = [ blank; line Theme.accent_bold s ] in
  let a = x.info.about in
  (match note with Some n -> heading "Your notes" @ notes inner n | None -> [])
  @ heading "Grading" @ grading inner a.assessment
  @ (if a.summary = "" then [] else heading "Summary" @ prose inner a.summary)
  @ if a.content = "" then [] else heading "Content" @ prose inner a.content

let inner_of size = Popup.inner_width ~max_width:96 size

(* the most the body can scroll, so the view never scrolls past the end *)
let max_scroll ?note x ((_, h) as size) =
  max 0 (List.length (lines ?note (inner_of size) x) - max 1 (h - 9))

let draw (f : Frame.t) scroll size screen =
  match f.selected with
  | None -> screen
  | Some x ->
      let inner = inner_of size in
      let header =
        I.hcat
          [
            Paint.code ~back:bg ~force_code:true f (code x);
            Canvas.space ~back:bg 2;
            line Theme.strong (Canvas.truncate (inner - 20) x.info.name);
            line Theme.dim (Printf.sprintf "  %d ECTS" (ects x));
          ]
      in
      let note = Code.Map.find_opt (code x) f.st.notes in
      let body = lines ?note inner x |> List.filteri (fun i _ -> i >= scroll) in
      let footer =
        Canvas.hjoin ~sep:(Canvas.space ~back:bg 3)
          ([ Paint.key_hint ~back:bg "↑↓" "scroll" ]
          @ [ Paint.key_hint ~back:bg "n" (if note = None then "add notes" else "edit notes") ]
          @ (if x.info.page = None then [] else [ Paint.key_hint ~back:bg "o" "course page" ])
          @ [ Paint.key_hint ~back:bg "Esc" "close" ])
      in
      Popup.overlay ~title:"Course" ~footer ~max_width:96 size (header :: body) screen
