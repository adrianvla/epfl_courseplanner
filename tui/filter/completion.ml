open Filter_syntax

type t = {
  first : int;
  last : int;
  choices : string list;
  index : int option;
  head : bool;
}

let heads =
  [
    "all";
    "any";
    "not";
    "level";
    "department";
    "is";
    "group";
    "listed";
    "season";
    "status";
    "ects";
    "search";
    "code";
    "name";
  ]

let literals = [ "compulsory"; "in-master" ]
let forms = List.map (fun h -> "(" ^ h) heads @ literals

let values (world : World.t) ~plain context =
  let cs = world.initial.courses in
  let codes () = List.map (fun x -> Code.to_string (Course.code x)) cs in
  let unique = List.sort_uniq String.compare in
  match context with
  | [] when plain -> forms @ codes () @ List.map (fun (x : Course.t) -> x.info.name) cs
  | [] -> forms
  | [] :: _ -> heads
  | ("all" :: _ | "any" :: _ | [ "not" ]) :: _ -> forms
  | [ "level" ] :: _ -> [ "BA"; "MA"; "bachelor"; "master" ]
  | [ "is" ] :: _ ->
      List.map (fun (c : Category.t) -> Category.name c.id) world.categories
  | [ "group" ] :: _ ->
      List.filter_map (fun (c : Category.t) -> c.group) world.categories |> unique
  | [ "department" ] :: _ ->
      codes ()
      |> List.filter_map (fun c ->
          match String.split_on_char '-' c with
          | d :: _ :: _ -> Some d
          | _ -> None)
      |> unique
  | [ "listed" ] :: _ -> [ "bachelor"; "master"; "minor" ]
  | [ "season" ] :: _ -> [ "autumn"; "spring" ]
  | [ "status" ] :: _ -> [ "in"; "maybe"; "out"; "taken" ]
  | [ "ects" ] :: _ -> [ ">="; "<="; "="; ">"; "<" ]
  | [ "ects"; _ ] :: _ -> List.map (fun x -> string_of_int (Course.ects x)) cs |> unique
  | ([ "code" ] | [ "search" ]) :: _ -> codes () |> unique
  | [ "name" ] :: _ ->
      List.map (fun (x : Course.t) -> Sexplib0.Sexp.to_string (Atom x.info.name)) cs
      |> unique
  | _ -> []

let suggest world text caret =
  let add arg = function
    | [] -> []
    | args :: rest -> (args @ [ arg ]) :: rest
  in
  let rec walk stack = function
    | t :: _
      when t.start <= caret && caret <= t.stop
           && List.mem t.kind [ Head; Atom; String_literal ] ->
        (stack, t.start, t.stop)
    | t :: rest when t.stop <= caret ->
        let stack =
          match (t.kind, stack) with
          | Open, _ -> [] :: stack
          | Close, _ :: outer -> add "()" outer
          | Close, [] | Space, _ -> stack
          | _ -> add t.word stack
        in
        walk stack rest
    | _ -> (stack, caret, caret)
  in
  let context, first, last = walk [] (tokens text) in
  let plain = context = [] && not (String.starts_with ~prefix:"(" (String.trim text)) in
  let first, last = if plain then (0, String.length text) else (first, last) in
  let prefix = String.lowercase_ascii (String.sub text first (caret - first)) in
  let candidates =
    if context = [] && not plain then []
    else values world ~plain:(plain && prefix <> "") context
  in
  let choices =
    candidates
    |> List.filter (fun s ->
        let word = String.lowercase_ascii s in
        String.starts_with ~prefix word
        || String.starts_with ~prefix:"(" word
           && String.starts_with ~prefix:("(" ^ prefix) word
        || String.starts_with ~prefix:"\"" word
           && String.starts_with ~prefix:("\"" ^ prefix) word)
  in
  {
    first;
    last;
    choices;
    index = None;
    head =
      (match context with
      | [] :: _ -> true
      | _ -> false);
  }

let common a b =
  let rec loop i =
    if i >= String.length a || i >= String.length b || a.[i] <> b.[i] then i
    else loop (i + 1)
  in
  let rec cut i =
    if i = String.length a || Char.code a.[i] land 0xc0 <> 0x80 then String.sub a 0 i
    else cut (i - 1)
  in
  cut (loop 0)

let advance text caret direction t =
  match t.choices with
  | [] -> None
  | first :: rest ->
      let n = List.length t.choices in
      let prefix = List.fold_left common first rest in
      let word, index =
        if
          n > 1 && t.index = None
          && String.length prefix > caret - t.first
          && direction > 0
        then (prefix, None)
        else
          let i =
            (Option.value ~default:(if direction > 0 then -1 else 0) t.index
            + direction + n)
            mod n
          in
          (List.nth t.choices i, Some i)
      in
      let space =
        index <> None
        && (t.head || String.starts_with ~prefix:"(" word)
        && (t.last = String.length text || text.[t.last] <> ' ')
      in
      let insert = if space then word ^ " " else word in
      let last = t.first + String.length insert in
      Some (insert, if n = 1 then None else Some { t with index; last })
