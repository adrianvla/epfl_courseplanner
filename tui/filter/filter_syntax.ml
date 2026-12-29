(* Tolerant tokenization for display and completion. Offsets are UTF-8 byte
   positions in the original input, even while a form or string is incomplete. *)
type kind = Open | Close | Space | String_literal | Head | Atom
type token = { kind : kind; start : int; stop : int; word : string }

let tokens text =
  let n = String.length text in
  let rec quoted i =
    if i >= n then n
    else
      match text.[i] with
      | '\\' -> quoted (i + 2)
      | '"' -> i + 1
      | _ -> quoted (i + 1)
  in
  let rec word i =
    if i = n then n
    else
      match text.[i] with
      | '(' | ')' | '"' | ' ' -> i
      | _ -> word (i + 1)
  in
  let rec scan acc head i =
    if i = n then List.rev acc
    else
      let kind, stop =
        match text.[i] with
        | '(' -> (Open, i + 1)
        | ')' -> (Close, i + 1)
        | ' ' -> (Space, i + 1)
        | '"' -> (String_literal, quoted (i + 1))
        | _ -> ((if head then Head else Atom), word i)
      in
      let token = { kind; start = i; stop; word = String.sub text i (stop - i) } in
      scan (token :: acc) (kind = Open || (head && kind = Space)) stop
  in
  scan [] false 0

open Notty

let style kind word =
  match kind with
  | Open | Close -> A.(fg yellow)
  | String_literal -> A.(fg green)
  | Head -> A.(fg cyan ++ st bold)
  | Atom when List.mem word [ "compulsory"; "in-master" ] -> A.(fg cyan ++ st bold)
  | Atom
    when int_of_string_opt word <> None || List.mem word [ "<"; ">"; "="; "<="; ">=" ] ->
      A.(fg magenta)
  | Atom -> A.(fg white)
  | Space -> A.empty

let render ?(base = A.empty) ?caret text =
  let paint t =
    let attr = A.(base ++ style t.kind t.word) in
    match caret with
    | Some i when t.start <= i && i < t.stop ->
        let j = i + Uchar.utf_decode_length (String.get_utf_8_uchar text i) in
        I.hcat
          [
            I.string attr (String.sub text t.start (i - t.start));
            I.string A.(attr ++ st reverse) (String.sub text i (j - i));
            I.string attr (String.sub text j (t.stop - j));
          ]
    | _ -> I.string attr t.word
  in
  let body = I.hcat (List.map paint (tokens text)) in
  if caret = Some (String.length text) then I.(body <|> string A.(base ++ st reverse) " ")
  else body
