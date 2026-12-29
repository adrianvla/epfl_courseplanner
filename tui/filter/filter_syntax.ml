(* Tolerant infix + S-expression tokenizer for highlighting and completion.
   Offsets are UTF-8 byte positions in the original input, even while incomplete. *)
type kind = Open | Close | Space | String_literal | Op | Head | Atom
type token = { kind : kind; start : int; stop : int; word : string }

let op_words = [ "and"; "or"; "not"; "implies" ]

let field_words =
  [
    "every";
    "any";
    "every-slot";
    "any-slot";
    "all";
    "block";
    "core";
    "is";
    "group";
    "level";
    "section";
    "dept";
    "department";
    "listed";
    "season";
    "status";
    "ects";
    "day";
    "start";
    "end";
    "slot";
    "sem";
    "before";
    "after";
    "search";
    "code";
    "name";
    "max-load";
    "no-clash";
    "at-least";
    "at-most";
    "distinct";
  ]

let tokens text =
  let n = String.length text in
  let is_delim = function
    | '(' | ')' | '"' | ' ' | '\t' | '!' | '&' | '|' | '<' | '>' | '=' -> true
    | _ -> false
  in
  let rec quoted i =
    if i >= n then n
    else
      match text.[i] with
      | '\\' -> quoted (i + 2)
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
        | ' ' | '\t' -> (Space, i + 1)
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
            let k =
              if List.mem w op_words then Op
              else if List.mem w field_words then Head
              else Atom
            in
            (k, j)
      in
      let token = { kind; start = i; stop; word = String.sub text i (stop - i) } in
      scan (token :: acc) stop
  in
  scan [] 0
