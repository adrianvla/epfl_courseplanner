(* Pure multi-line UTF-8 text buffer: a Text_input.t whose text may hold '\n', plus the
   moves that only make sense across lines, and soft wrapping for display.
   Zero dependency on Notty or Theme. *)

type t = Text_input.t

type action =
  | Edit of Text_input.action  (** character-level edits, shared with Text_input *)
  | Newline
  | Up
  | Down
  | Line_home
  | Line_end

let line_start text i =
  match String.rindex_from_opt text (i - 1) '\n' with
  | Some j when i > 0 -> j + 1
  | _ -> 0

let line_end text i =
  match String.index_from_opt text i '\n' with
  | Some j -> j
  | None -> String.length text

(* characters (not bytes) from [a] to [b] *)
let chars text a b =
  let rec go i n = if i >= b then n else go (Text_input.next_boundary text i) (n + 1) in
  go a 0

(* the byte offset [col] characters into the line starting at [ls], or its end *)
let at_col text ls col =
  let le = line_end text ls in
  let rec go i n = if n = 0 || i >= le then i else go (Text_input.next_boundary text i) (n - 1) in
  go ls col

let update (e : t) = function
  | Edit a -> Text_input.update e a
  | Newline -> Text_input.update e (Insert (Uchar.of_char '\n'))
  | Line_home -> { e with caret = line_start e.text e.caret }
  | Line_end -> { e with caret = line_end e.text e.caret }
  | Up ->
      let ls = line_start e.text e.caret in
      if ls = 0 then { e with caret = 0 }
      else
        let col = chars e.text ls e.caret in
        { e with caret = at_col e.text (line_start e.text (ls - 1)) col }
  | Down ->
      let le = line_end e.text e.caret in
      if le >= String.length e.text then { e with caret = String.length e.text }
      else
        let col = chars e.text (line_start e.text e.caret) e.caret in
        { e with caret = at_col e.text (le + 1) col }

(* Soft wrap for display: every row as a byte range [a, b) of [text]. A line breaks after
   its last space that fits, or mid-word when a word is wider than [width]. [measure]
   gives a piece's display width, so wide characters count as they are drawn. *)
let rows ~measure ~width text =
  let width = max 1 width in
  let wrap_line ls le =
    let rec go a acc =
      if a >= le then List.rev acc
      else
        (* walk forward while the row fits, remembering the last break after a space *)
        let rec fit i w last_space =
          if i >= le then (le, le)
          else
            let j = Text_input.next_boundary text i in
            let w' = w + measure (String.sub text i (j - i)) in
            if w' > width then (i, last_space)
            else fit j w' (if text.[i] = ' ' then j else last_space)
        in
        let stop, space = fit a 0 a in
        if stop >= le then List.rev ((a, le) :: acc)
        else
          let b = if space > a then space else max stop (Text_input.next_boundary text a) in
          go b ((a, b) :: acc)
    in
    match go ls [] with [] -> [ (ls, le) ] | r -> r
  in
  let rec lines ls acc =
    let le = line_end text ls in
    let acc = List.rev_append (wrap_line ls le) acc in
    if le >= String.length text then List.rev acc else lines (le + 1) acc
  in
  lines 0 []

(* the row holding the caret: the first whose range contains it, or that it ends *)
let caret_row rows caret =
  let rec go i = function
    | [] -> max 0 (i - 1)
    | (a, b) :: rest -> if caret >= a && (caret < b || (caret = b && (rest = [] || fst (List.hd rest) > b))) then i else go (i + 1) rest
  in
  go 0 rows
