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
