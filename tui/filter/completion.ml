open Expr_lexer

type t = {
  first : int;
  last : int;
  choices : string list;
  index : int option;
  head : bool;
}

let expr_starters =
  [
    "not";
    "start";
    "end";
    "lecture";
    "exercises";
    "lab";
    "mon";
    "tue";
    "wed";
    "thu";
    "fri";
    "block";
    "proped";
    "core";
    "cat";
    "grade";
    "graded";
    "compensated";
    "section";
    "before";
    "after";
    "sem";
    "ects";
    "in-section";
    "untimed";
    "BA";
    "MA";
    "hors-plan";
    "autumn";
    "spring";
    "in";
    "maybe";
    "out";
    "taken";
    "compulsory";
    "dept";
    "is";
    "group";
    "code";
    "name";
    "search";
    "every";
    "any";
    "exam";
    "share";
  ]

let constraint_starters =
  [
    "max-load";
    "no-clash";
    "prefer";
    "prereqs-met";
    "recommended-met";
    "offered";
    "ects";
    "avg";
    "distinct";
  ]
  @ expr_starters

let connectives = [ "and"; "or"; "->" ]

let unique xs = List.sort_uniq String.compare xs

let candidates_for ?profile (world : World.t) ~constraints prev_tokens =
  let p = Option.value ~default:world.profile profile in
  let cs = world.initial.courses in
  let codes () = List.map (fun x -> Code.to_string (Course.code x)) cs in
  let starters = if constraints then constraint_starters else expr_starters in
  let rev_words =
    prev_tokens
    |> List.filter (fun tk -> tk.kind <> Space)
    |> List.rev
    |> List.map (fun tk -> String.lowercase_ascii tk.word)
  in
  let sems () = List.map (Profile.short_tag p) (Profile.span p) in
  let depts () =
    codes ()
    |> List.filter_map (fun c ->
        match String.split_on_char '-' c with
        | d :: _ :: _ -> Some d
        | _ -> None)
    |> unique
  in
  match rev_words with
  | [] -> starters
  | "(" :: _ | "and" :: _ | "or" :: _ | "not" :: _ | "->" :: _ | "=>" :: _ | "implies" :: _
  | "&&" :: _ | "||" :: _ | "!" :: _ | "every" :: _ | "any" :: _ ->
      expr_starters
  | "block" :: _ | "=" :: "block" :: _ -> Filter.block_names world.categories
  | "proped" :: _ | "=" :: "proped" :: _ -> Filter.proped_names world.categories
  | "core" :: _ | "=" :: "core" :: _ -> Filter.core_names world.categories @ connectives
  | ("cat" | "is") :: _ | "=" :: ("cat" | "is") :: _ -> Filter.cat_paths world.categories
  | "section" :: _ | "=" :: "section" :: _ -> Program.all_ids world.available
  | ("dept" | "department") :: _ | "=" :: ("dept" | "department") :: _ -> depts ()
  | "listed" :: _ | "=" :: "listed" :: _ -> Filter.listed_names
  | "season" :: _ | "=" :: "season" :: _ -> Filter.season_names
  | "status" :: _ | "=" :: "status" :: _ -> Filter.status_names
  | "level" :: _ | "=" :: "level" :: _ -> Filter.level_names
  | "day" :: _ | "=" :: "day" :: _ -> Filter.day_names
  | "slot" :: _ | "=" :: "slot" :: _ -> Filter.slot_kind_names
  | "exam" :: _ -> List.map fst Assessment.forms
  | "share" :: _ -> List.map fst Assessment.kinds
  | k :: "share" :: _ when List.mem_assoc k Assessment.kinds -> Filter.comparison_names
  | ("=" | "<" | "<=" | ">" | ">=") :: k :: "share" :: _ when List.mem_assoc k Assessment.kinds ->
      [ "0%"; "25%"; "50%"; "80%"; "100%" ]
  | "max-load" :: _ -> [ "30cr"; "36cr"; "40cr"; "42cr" ]
  | "no-clash" :: _ -> [ "lecture"; "lab"; "exercises"; "not" ] @ expr_starters
  | "prefer" :: _ -> [ "lecture"; "lab"; "exercises"; "block"; "core" ] @ expr_starters
  | ("avg" | "distinct") :: _ -> Filter.cat_paths world.categories @ expr_starters
  | ("start" | "end" | "ects" | "grade" | "sem") :: _ -> Filter.comparison_names
  | ("=" | "<" | "<=" | ">" | ">=") :: "grade" :: _ -> [ "4.0"; "4.5"; "5.0"; "5.5"; "6.0" ]
  | ("=" | "<" | "<=" | ">" | ">=") :: "start" :: _ ->
      [ "8h"; "9h"; "10h"; "11h"; "12h"; "13h"; "14h" ]
  | ("=" | "<" | "<=" | ">" | ">=") :: "end" :: _ ->
      [ "15h"; "16h"; "17h"; "18h"; "19h" ]
  | ("=" | "<" | "<=" | ">" | ">=") :: "ects" :: _ ->
      List.map (fun x -> Printf.sprintf "%dcr" (Course.ects x)) cs |> unique
  | ("=" | "<" | "<=" | ">" | ">=") :: ")" :: _ ->
      [ "target"; "4.0"; "4"; "10cr"; "32cr"; "40cr"; "120cr" ]
  | ("before" | "after") :: _ | ("=" | "<" | "<=" | ">" | ">=") :: "sem" :: _ ->
      sems () @ unique (codes ())
  | ("code" | "search") :: _ -> unique (codes ())
  | "name" :: _ ->
      List.map (fun (x : Course.t) -> Sexplib0.Sexp.to_string (Atom x.info.name)) cs
      |> unique
  | _ -> connectives

let suggest ?profile ?(constraints = false) world text caret =
  let toks = tokens text in
  let active =
    List.find_opt
      (fun tk ->
        tk.start <= caret && caret <= tk.stop
        && List.mem tk.kind [ Head; Atom; Op; String_literal ])
      toks
  in
  let first, last, prev_tokens =
    match active with
    | Some tk ->
        ( tk.start,
          tk.stop,
          List.filter (fun t -> t.stop <= tk.start) toks )
    | None -> (caret, caret, List.filter (fun t -> t.stop <= caret) toks)
  in
  let prefix = String.lowercase_ascii (String.sub text first (caret - first)) in
  let candidates = candidates_for ?profile world ~constraints prev_tokens in
  let choices =
    candidates
    |> List.filter (fun s ->
        let w = String.lowercase_ascii s in
        String.starts_with ~prefix w
        || String.starts_with ~prefix:"\"" w && String.starts_with ~prefix:("\"" ^ prefix) w)
  in
  { first; last; choices; index = None; head = prev_tokens = [] }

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
          let base = Option.value ~default:(if direction > 0 then -1 else 0) t.index in
          let i = Cursor.cycle ~len:n direction base in
          (List.nth t.choices i, Some i)
      in
      let needs_space =
        index <> None
        && (t.last = String.length text || text.[t.last] <> ' ')
      in
      let insert = if needs_space then word ^ " " else word in
      let last = t.first + String.length insert in
      Some (insert, if n = 1 then None else Some { t with index; last })
