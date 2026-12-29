(* Single canonical lossless lexer for the predicate & constraint language.
   Shared by:
   - Filter_format (infix parser)
   - Paint.filter_expr (syntax highlighting)
   - Completion (context-aware Tab completion)
   Offsets are UTF-8 byte positions in the original input, even while incomplete. *)

type kind = Open | Close | Space | String_literal | Op | Head | Atom
type token = { kind : kind; start : int; stop : int; word : string }

let extra_heads =
  [ "max-load"; "no-clash"; "prefer"; "at-least"; "at-most"; "distinct"; "avg"; "target" ]
let is_head w = List.mem w Filter.field_words || List.mem w extra_heads
let is_op_word w = List.mem w Filter.op_words

let tokens text =
  let n = String.length text in
  let is_delim = function
    | '(' | ')' | '"' | ' ' | '\t' | '\n' | '\r' | '!' | '&' | '|' | '<' | '>' | '=' -> true
    | _ -> false
  in
  let rec quoted i =
    if i >= n then n
    else
      match text.[i] with
      | '\\' -> quoted (min n (i + 2))
      | '"' -> i + 1
      | _ -> quoted (i + 1)
  in
  let rec word i =
    if i >= n || is_delim text.[i] then i
    else if text.[i] = '-' && i + 1 < n && text.[i + 1] = '>' then i
    else word (i + 1)
  in
  let rec scan acc i =
    if i >= n then List.rev acc
    else
      let kind, stop =
        match text.[i] with
        | '(' -> (Open, i + 1)
        | ')' -> (Close, i + 1)
        | ' ' | '\t' | '\n' | '\r' -> (Space, i + 1)
        | '"' -> (String_literal, quoted (i + 1))
        | '!' -> (Op, i + 1)
        | '-' when i + 1 < n && text.[i + 1] = '>' -> (Op, i + 2)
        | '=' when i + 1 < n && text.[i + 1] = '>' -> (Op, i + 2)
        | '<' when i + 1 < n && text.[i + 1] = '=' -> (Op, i + 2)
        | '>' when i + 1 < n && text.[i + 1] = '=' -> (Op, i + 2)
        | '&' when i + 1 < n && text.[i + 1] = '&' -> (Op, i + 2)
        | '|' when i + 1 < n && text.[i + 1] = '|' -> (Op, i + 2)
        | '<' | '>' | '=' | '&' | '|' -> (Op, i + 1)
        | _ ->
            let j = word i in
            let w = String.lowercase_ascii (String.sub text i (j - i)) in
            let k = if is_op_word w then Op else if is_head w then Head else Atom in
            (k, j)
      in
      let token = { kind; start = i; stop; word = String.sub text i (stop - i) } in
      scan (token :: acc) stop
  in
  scan [] 0

(* Decode a String_literal token into its unescaped string, or Error if unclosed. *)
let unquote raw =
  let n = String.length raw in
  if n < 2 || raw.[0] <> '"' || raw.[n - 1] <> '"' then Error "unclosed string literal"
  else
    let buf = Buffer.create (n - 2) in
    let rec go i =
      if i >= n - 1 then Ok (Buffer.contents buf)
      else if raw.[i] = '\\' && i + 1 < n - 1 then (
        Buffer.add_char buf raw.[i + 1];
        go (i + 2))
      else (
        Buffer.add_char buf raw.[i];
        go (i + 1))
    in
    go 1
