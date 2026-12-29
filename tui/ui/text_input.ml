(* Pure UTF-8 single-line text buffer shared by Grade and Equivalence popups.
   Zero dependency on Filter_editor, Notty, or Theme. *)

type t = { text : string; caret : int }

type action =
  | Insert of Uchar.t
  | Left
  | Right
  | Home
  | End
  | Delete
  | Backspace
  | Clear

let empty = { text = ""; caret = 0 }
let of_string text = { text; caret = String.length text }

let prev_boundary text i =
  let rec go j =
    if j <= 0 then 0
    else if Char.code text.[j] land 0xc0 = 0x80 then go (j - 1)
    else j
  in
  go (i - 1)

let next_boundary text i =
  let n = String.length text in
  if i >= n then n
  else i + Uchar.utf_decode_length (String.get_utf_8_uchar text i)

let replace e i j s =
  let n = String.length e.text in
  let text = String.sub e.text 0 i ^ s ^ String.sub e.text j (n - j) in
  { text; caret = i + String.length s }

let update e = function
  | Left -> { e with caret = prev_boundary e.text e.caret }
  | Right -> { e with caret = next_boundary e.text e.caret }
  | Home -> { e with caret = 0 }
  | End -> { e with caret = String.length e.text }
  | Clear -> empty
  | Delete -> replace e e.caret (next_boundary e.text e.caret) ""
  | Backspace -> replace e (prev_boundary e.text e.caret) e.caret ""
  | Insert u ->
      let buf = Buffer.create 4 in
      Buffer.add_utf_8_uchar buf u;
      replace e e.caret e.caret (Buffer.contents buf)
