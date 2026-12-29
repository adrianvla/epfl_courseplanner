(* Shared grammar for degree rules, catalogue filters, and unified constraints.
   Supports natural infix predicate syntax for students:
     exercises or start >= 10
     (lab or lecture) -> start >= 10
     not fri
     fri -> end <= 12
     block c and before MA1
     max-load 36
     at-least 22 ects (block a)
   while keeping full S-expression decoding for rules.sexp and saved edits.sexp. *)
open Sexplib0
open Decode
open Filter

let level s =
  let* a = atom s in
  match String.lowercase_ascii a with
  | "ba" | "bachelor" -> Ok Category.Bachelor
  | "ma" | "master" -> Ok Category.Master
  | _ -> fail s "expected BA (bachelor) or MA (master)"

let comparison = enum Filter.comparisons
let status = enum Filter.statuses
let day = enum Filter.days
let slot_kind = enum Filter.slot_kinds

let hour s =
  let* h = int s in
  if h < 7 || h > 23 then fail s "expected an hour between 7 and 23" else Ok h

let resolve_target ~profile a =
  match Sem.of_string (String.uppercase_ascii a) with
  | Ok t -> Ok (Sem_target t)
  | Error _ -> (
      match Option.bind profile (fun p -> Profile.of_tag p (String.uppercase_ascii a)) with
      | Some t -> Ok (Sem_target t)
      | None -> (
          match Code.of_string (String.uppercase_ascii a) with
          | Ok c -> Ok (Course_target c)
          | Error _ -> (
              match Code.of_string a with
              | Ok c -> Ok (Course_target c)
              | Error _ -> Error "expected a semester (BA5, MA1, A28) or course code")))

let target ~profile s =
  let* a = atom s in
  match resolve_target ~profile a with
  | Ok t -> Ok t
  | Error msg -> fail s "%s" msg

let block_id b =
  let b = String.lowercase_ascii b in
  Category.Id (if String.starts_with ~prefix:"block-" b then b else "block-" ^ b)

let core_id c =
  let c = String.lowercase_ascii c in
  Category.Id (if String.starts_with ~prefix:"core-" c then c else "core-" ^ c)

(* ── 1. S-expression decoder (used by rules.sexp and backward-compatible edits.sexp) ── *)
let rec decode ?profile : Filter.t Decode.t = function
  | Sexp.Atom "in-master" -> Ok In_master
  | Sexp.Atom "in-section" -> Ok In_section
  | Sexp.Atom "compulsory" -> Ok Compulsory
  | Sexp.Atom "untimed" -> Ok Untimed
  | Sexp.Atom a as s -> fail s "expected a filter, got %s. Try (search %s)" a a
  | s -> (
      let* head, args = form s in
      let unary make d =
        match args with
        | [ a ] -> map make d a
        | _ -> fail s "%s takes one argument" head
      in
      let cmp_hour make =
        match args with
        | [ op; h ] ->
            let* op = comparison op in
            map (fun h -> make op h) hour h
        | _ -> fail s "expected (%s OP HOUR), e.g. (%s >= 9)" head head
      in
      match head with
      | "block" -> unary (fun b -> Is (block_id b)) atom
      | "core" -> unary (fun c -> Is (core_id c)) atom
      | "is" -> unary (fun c -> Is (Category.Id c)) atom
      | "group" -> unary (fun g -> Group g) atom
      | "level" -> unary (fun l -> Level l) level
      | "section" -> unary (fun sec -> Section sec) atom
      | "department" -> unary (fun d -> Department d) atom
      | "listed" -> unary (fun l -> Listed l) Catalog_format.listed
      | "season" -> unary (fun v -> Season v) Catalog_format.season
      | "status" -> unary (fun v -> Status v) status
      | "day" -> unary (fun d -> On_day d) day
      | "start" -> cmp_hour (fun op h -> Start (op, h))
      | "end" -> cmp_hour (fun op h -> End (op, h))
      | "slot" -> unary (fun k -> Slot_kind k) slot_kind
      | "sem" -> (
          match args with
          | [ op; tgt ] ->
              let* op = comparison op in
              map (fun t -> Sem_cmp (op, t)) (target ~profile) tgt
          | _ -> fail s "expected (sem OP TARGET), e.g. (sem < MA2)")
      | "before" -> unary (fun t -> Sem_cmp (Lt, t)) (target ~profile)
      | "after" -> unary (fun t -> Sem_cmp (Gt, t)) (target ~profile)
      | "implies" -> (
          match args with
          | [ a; b ] ->
              let* a = decode ?profile a in
              let* b = decode ?profile b in
              Ok (Filter.implies a b)
          | _ -> fail s "implies takes two filters, e.g. (implies (block c) (before MA2))")
      | "search" -> unary (fun v -> Search (Either, v)) atom
      | "code" -> unary (fun v -> Search (Code, v)) atom
      | "name" -> unary (fun v -> Search (Name, v)) atom
      | "ects" -> (
          match args with
          | [ op; n ] ->
              let* op = comparison op in
              map (fun n -> Credits (op, n)) int n
          | _ -> fail s "expected (ects OP N), e.g. (ects >= 4)")
      | "all" -> Result.map (fun fs -> All fs) (all (decode ?profile) args)
      | "any" -> Result.map (fun fs -> Any fs) (all (decode ?profile) args)
      | "not" -> unary (fun f -> Not f) (decode ?profile)
      | "every-slot" -> unary (fun f -> Every_slot f) (decode ?profile)
      | "any-slot" -> unary (fun f -> Any_slot f) (decode ?profile)
      | _ -> fail s "unknown filter %s" head)

(* ── 2. Clean student-friendly infix lexer & recursive-descent parser ── *)
type tok =
  | LParen
  | RParen
  | Arrow
  | Bang
  | And_op
  | Or_op
  | Cmp of comparison
  | Str of string
  | Word of string

let lex text =
  let n = String.length text in
  let is_ws = function
    | ' ' | '\t' | '\n' | '\r' -> true
    | _ -> false
  in
  let is_delim = function
    | '(' | ')' | '"' | '!' | '&' | '|' | '<' | '>' | '=' -> true
    | c -> is_ws c
  in
  let rec read_str buf i =
    if i >= n then Error "unclosed string literal"
    else
      match text.[i] with
      | '"' -> Ok (Buffer.contents buf, i + 1)
      | '\\' when i + 1 < n ->
          Buffer.add_char buf text.[i + 1];
          read_str buf (i + 2)
      | c ->
          Buffer.add_char buf c;
          read_str buf (i + 1)
  in
  let rec read_word i =
    if i >= n || is_delim text.[i] then i
    else if text.[i] = '-' && i + 1 < n && text.[i + 1] = '>' then i
    else read_word (i + 1)
  in
  let rec go acc i =
    if i >= n then Ok (List.rev acc)
    else if is_ws text.[i] then go acc (i + 1)
    else
      match text.[i] with
      | '(' -> go (LParen :: acc) (i + 1)
      | ')' -> go (RParen :: acc) (i + 1)
      | '!' -> go (Bang :: acc) (i + 1)
      | '-' when i + 1 < n && text.[i + 1] = '>' -> go (Arrow :: acc) (i + 2)
      | '=' when i + 1 < n && text.[i + 1] = '>' -> go (Arrow :: acc) (i + 2)
      | '=' -> go (Cmp Eq :: acc) (i + 1)
      | '<' when i + 1 < n && text.[i + 1] = '=' -> go (Cmp Le :: acc) (i + 2)
      | '<' -> go (Cmp Lt :: acc) (i + 1)
      | '>' when i + 1 < n && text.[i + 1] = '=' -> go (Cmp Ge :: acc) (i + 2)
      | '>' -> go (Cmp Gt :: acc) (i + 1)
      | '&' when i + 1 < n && text.[i + 1] = '&' -> go (And_op :: acc) (i + 2)
      | '&' -> go (And_op :: acc) (i + 1)
      | '|' when i + 1 < n && text.[i + 1] = '|' -> go (Or_op :: acc) (i + 2)
      | '|' -> go (Or_op :: acc) (i + 1)
      | '"' -> (
          match read_str (Buffer.create 16) (i + 1) with
          | Ok (s, j) -> go (Str s :: acc) j
          | Error e -> Error e)
      | _ ->
          let j = read_word i in
          let w = String.sub text i (j - i) in
          go (Word w :: acc) j
  in
  go [] 0

let parse_int_word = function
  | Word s :: rest -> (
      match int_of_string_opt s with
      | Some n -> Ok (n, rest)
      | None -> Error (Printf.sprintf "expected a number, got %s" s))
  | _ -> Error "expected a number"

let parse_hour_word ts =
  match parse_int_word ts with
  | Ok (h, rest) when h >= 7 && h <= 23 -> Ok (h, rest)
  | Ok (h, _) -> Error (Printf.sprintf "expected an hour between 7 and 23, got %d" h)
  | Error e -> Error e

let skip_eq = function
  | Cmp Eq :: rest -> rest
  | ts -> ts

let take_word = function
  | Word s :: rest | Str s :: rest -> Ok (s, rest)
  | _ -> Error "expected a value"

let parse_enum name pairs ts =
  match take_word (skip_eq ts) with
  | Error e -> Error e
  | Ok (s, rest) -> (
      match List.assoc_opt (String.lowercase_ascii s) pairs with
      | Some v -> Ok (v, rest)
      | None ->
          Error
            (Printf.sprintf "unknown %s %S (expected %s)" name s
               (String.concat " | " (List.map fst pairs))))

let parse_cmp = function
  | Cmp op :: rest -> Ok (op, rest)
  | _ -> Error "expected a comparison (=, <, <=, >, >=)"

let parse_infix_expr ?profile categories tokens =
  let core_names = Filter.core_names categories in
  let rec parse_implies ts =
    let* lhs, ts = parse_or ts in
    match ts with
    | Arrow :: rest | Word ("implies" | "IMPLIES") :: rest ->
        let* rhs, rest = parse_implies rest in
        Ok (Filter.implies lhs rhs, rest)
    | _ -> Ok (lhs, ts)
  and parse_or ts =
    let* first, ts = parse_and ts in
    let rec loop acc = function
      | (Or_op | Word ("or" | "OR")) :: rest ->
          let* rhs, rest = parse_and rest in
          loop (rhs :: acc) rest
      | rest ->
          let fs = List.rev acc in
          Ok ((match fs with [ f ] -> f | _ -> Filter.smart_or fs), rest)
    in
    loop [ first ] ts
  and parse_and ts =
    let* first, ts = parse_unary ts in
    let rec loop acc = function
      | (And_op | Word ("and" | "AND")) :: rest ->
          let* rhs, rest = parse_unary rest in
          loop (rhs :: acc) rest
      | rest ->
          let fs = List.rev acc in
          Ok ((match fs with [ f ] -> f | _ -> All fs), rest)
    in
    loop [ first ] ts
  and parse_unary = function
    | (Bang | Word ("not" | "NOT")) :: rest ->
        let* f, rest = parse_unary rest in
        Ok (Filter.smart_not f, rest)
    | Word ("every" | "every-slot") :: rest ->
        let* f, rest = parse_unary rest in
        Ok (Every_slot f, rest)
    | Word ("any" | "any-slot") :: rest ->
        let* f, rest = parse_unary rest in
        Ok (Any_slot f, rest)
    | ts -> parse_atom ts
  and parse_atom = function
    | LParen :: rest -> (
        let* f, rest = parse_implies rest in
        match rest with
        | RParen :: rest -> Ok (f, rest)
        | _ -> Error "expected closing ')'")
    | Str s :: rest -> Ok (Search (Either, s), rest)
    | Word raw :: rest -> (
        let w = String.lowercase_ascii raw in
        match w with
        (* bare day / slot / status / season / level / flag literals *)
        | "mon" -> Ok (On_day Slot.Mon, rest)
        | "tue" -> Ok (On_day Slot.Tue, rest)
        | "wed" -> Ok (On_day Slot.Wed, rest)
        | "thu" -> Ok (On_day Slot.Thu, rest)
        | "fri" -> Ok (On_day Slot.Fri, rest)
        | "lecture" -> Ok (Slot_kind Slot.Lecture, rest)
        | "exercises" -> Ok (Slot_kind Slot.Exercises, rest)
        | "lab" -> Ok (Slot_kind Slot.Lab, rest)
        | "in" -> Ok (Status In, rest)
        | "maybe" -> Ok (Status Maybe, rest)
        | "out" -> Ok (Status Out, rest)
        | "taken" -> Ok (Status Taken, rest)
        | "autumn" -> Ok (Season Sem.Autumn, rest)
        | "spring" -> Ok (Season Sem.Spring, rest)
        | "ba" | "bachelor" -> Ok (Level Category.Bachelor, rest)
        | "ma" | "master" -> Ok (Level Category.Master, rest)
        | "in-master" -> Ok (In_master, rest)
        | "in-section" -> Ok (In_section, rest)
        | "compulsory" -> Ok (Compulsory, rest)
        | "untimed" -> Ok (Untimed, rest)
        (* field comparisons *)
        | "start" ->
            let* op, rest = parse_cmp rest in
            let* h, rest = parse_hour_word rest in
            Ok (Start (op, h), rest)
        | "end" ->
            let* op, rest = parse_cmp rest in
            let* h, rest = parse_hour_word rest in
            Ok (End (op, h), rest)
        | "ects" ->
            let* op, rest = parse_cmp rest in
            let* n, rest = parse_int_word rest in
            Ok (Credits (op, n), rest)
        | "sem" ->
            let* op, rest = parse_cmp rest in
            let* s, rest = take_word rest in
            let* t = resolve_target ~profile s in
            Ok (Sem_cmp (op, t), rest)
        | "before" ->
            let* s, rest = take_word rest in
            let* t = resolve_target ~profile s in
            Ok (Sem_cmp (Lt, t), rest)
        | "after" ->
            let* s, rest = take_word rest in
            let* t = resolve_target ~profile s in
            Ok (Sem_cmp (Gt, t), rest)
        (* compartmentalized category / metadata predicates *)
        | "block" ->
            let* b, rest = take_word (skip_eq rest) in
            Ok (Is (block_id b), rest)
        | "core" -> (
            match rest with
            | Cmp Eq :: Word c :: rest' -> Ok (Is (core_id c), rest')
            | Word c :: rest'
              when List.mem (String.lowercase_ascii c) core_names
                   || String.starts_with ~prefix:"core-" (String.lowercase_ascii c) ->
                Ok (Is (core_id c), rest')
            | _ -> Ok (Group "core", rest))
        | "is" ->
            let* c, rest = take_word (skip_eq rest) in
            Ok (Is (Category.Id c), rest)
        | "group" ->
            let* g, rest = take_word (skip_eq rest) in
            Ok (Group g, rest)
        | "section" ->
            let* sec, rest = take_word (skip_eq rest) in
            Ok (Section sec, rest)
        | "dept" | "department" ->
            let* d, rest = take_word (skip_eq rest) in
            Ok (Department d, rest)
        | "day" ->
            let* d, rest = parse_enum "day" Filter.days rest in
            Ok (On_day d, rest)
        | "slot" ->
            let* k, rest = parse_enum "slot" Filter.slot_kinds rest in
            Ok (Slot_kind k, rest)
        | "status" ->
            let* st, rest = parse_enum "status" Filter.statuses rest in
            Ok (Status st, rest)
        | "season" ->
            let* s, rest =
              parse_enum "season" [ ("autumn", Sem.Autumn); ("spring", Sem.Spring) ] rest
            in
            Ok (Season s, rest)
        | "level" ->
            let* l, rest =
              parse_enum "level"
                [
                  ("ba", Category.Bachelor);
                  ("bachelor", Category.Bachelor);
                  ("ma", Category.Master);
                  ("master", Category.Master);
                ]
                rest
            in
            Ok (Level l, rest)
        | "listed" ->
            let* l, rest =
              parse_enum "listed"
                [
                  ("bachelor", Course.In_bachelor);
                  ("master", Course.In_master);
                  ("minor", Course.In_minor);
                ]
                rest
            in
            Ok (Listed l, rest)
        | "code" ->
            let* v, rest = take_word (skip_eq rest) in
            Ok (Search (Code, v), rest)
        | "name" ->
            let* v, rest = take_word (skip_eq rest) in
            Ok (Search (Name, v), rest)
        | "search" ->
            let* v, rest = take_word (skip_eq rest) in
            Ok (Search (Either, v), rest)
        | _ -> Error (Printf.sprintf "unknown term %S" raw))
    | [] -> Error "unexpected end of expression"
    | RParen :: _ -> Error "unexpected ')'"
    | Bang :: _ -> Error "unexpected '!'"
    | Arrow :: _ -> Error "expected expression before '->'"
    | And_op :: _ -> Error "expected expression before 'and'"
    | Or_op :: _ -> Error "expected expression before 'or'"
    | Cmp _ :: _ -> Error "expected a field (start, end, ects, sem) before comparison"
  in
  let* f, rest = parse_implies tokens in
  match rest with
  | [] -> Ok f
  | Word w :: _ -> Error (Printf.sprintf "unexpected %S (missing 'and' or 'or'?)" w)
  | _ -> Error "unexpected trailing tokens"

let parse_sexp_expr ?profile categories text =
  match Parsexp.Single.parse_string text with
  | Error e ->
      Error
        (Printf.sprintf "Column %d: %s"
           ((Parsexp.Parse_error.position e).col + 1)
           (Parsexp.Parse_error.message e))
  | Ok s -> (
      let* f = Result.map_error (fun e -> e.msg) (decode ?profile s) in
      match Filter.errors categories f with
      | [] -> Ok f
      | msg :: _ -> Error msg)

let validate categories f =
  match Filter.errors categories f with
  | [] -> Ok f
  | msg :: _ -> Error msg

let parse_expr ?profile categories text =
  let text = String.trim text in
  if text = "" then Error "expression cannot be empty"
  else
    let infix_res =
      let* toks = lex text in
      let* f = parse_infix_expr ?profile categories toks in
      validate categories f
    in
    match infix_res with
    | Ok f -> Ok f
    | Error err ->
        if text.[0] = '(' then
          match parse_sexp_expr ?profile categories text with
          | Ok f -> Ok f
          | Error _ -> Error err
        else Error err

let parse_infix_constraint ?profile categories tokens =
  match tokens with
  | [ Word "prereqs-met" ] -> Ok Plan_constraint.Prereqs_met
  | [ Word "recommended-met" ] -> Ok Plan_constraint.Recommended_met
  | [ Word "offered" ] -> Ok Plan_constraint.Offered
  | [ Word "no-clash" ] -> Ok (Plan_constraint.No_clash (Filter.All []))
  | Word "no-clash" :: expr_toks ->
      let* f = parse_infix_expr ?profile categories expr_toks in
      let* f = validate categories f in
      Ok (Plan_constraint.No_clash f)
  | Word "max-load" :: rest -> (
      let rest =
        match rest with
        | (Cmp Eq | Cmp Le) :: r -> r
        | r -> r
      in
      match parse_int_word rest with
      | Ok (k, []) when k > 0 -> Ok (Plan_constraint.Max_load k)
      | Ok (_, []) -> Error "max-load must be positive"
      | Ok _ -> Error "expected: max-load N"
      | Error e -> Error e)
  | Word (("at-least" | "at-most") as b) :: rest -> (
      let* k, rest = parse_int_word rest in
      let bound = if b = "at-least" then Rules.At_least k else Rules.At_most k in
      match rest with
      | Word (("ects" | "distinct") as kind) :: expr_toks ->
          let* f = parse_infix_expr ?profile categories expr_toks in
          let* f = validate categories f in
          let measure = if kind = "ects" then Rules.Ects f else Rules.Distinct f in
          Ok (Plan_constraint.Degree_rule { bound; measure })
      | _ -> Error (Printf.sprintf "expected: %s N ects EXPR (or distinct EXPR)" b))
  | _ ->
      let* f = parse_infix_expr ?profile categories tokens in
      let* f = validate categories f in
      Ok (Plan_constraint.Forall (Filter.lift_slot_constraint f))

let parse_sexp_constraint ?profile categories text =
  match Parsexp.Single.parse_string text with
  | Error e ->
      Error
        (Printf.sprintf "Column %d: %s"
           ((Parsexp.Parse_error.position e).col + 1)
           (Parsexp.Parse_error.message e))
  | Ok (Sexp.Atom "prereqs-met") -> Ok Plan_constraint.Prereqs_met
  | Ok (Sexp.Atom "recommended-met") -> Ok Plan_constraint.Recommended_met
  | Ok (Sexp.Atom "offered") -> Ok Plan_constraint.Offered
  | Ok (Sexp.Atom "no-clash") | Ok (Sexp.List [ Sexp.Atom "no-clash" ]) ->
      Ok (Plan_constraint.No_clash (Filter.All []))
  | Ok (Sexp.List [ Sexp.Atom "no-clash"; f ]) -> (
      match decode ?profile f with
      | Error e -> Error e.msg
      | Ok pred ->
          let* pred = validate categories pred in
          Ok (Plan_constraint.No_clash pred))
  | Ok (Sexp.List [ Sexp.Atom "max-load"; n ]) -> (
      match int n with
      | Ok k when k > 0 -> Ok (Plan_constraint.Max_load k)
      | Ok _ -> Error "max-load must be positive"
      | Error e -> Error e.msg)
  | Ok (Sexp.List [ Sexp.Atom (("at-least" | "at-most") as b); n; m ]) -> (
      let decode_rule () =
        let* k = int n in
        let bound = if b = "at-least" then Rules.At_least k else Rules.At_most k in
        let* head, args = form m in
        match (head, args) with
        | "ects", [ f ] ->
            let* f = decode ?profile f in
            Ok (Plan_constraint.Degree_rule { bound; measure = Rules.Ects f }, f)
        | "distinct", [ f ] ->
            let* f = decode ?profile f in
            Ok (Plan_constraint.Degree_rule { bound; measure = Rules.Distinct f }, f)
        | _ -> fail m "expected (ects FILTER) or (distinct FILTER)"
      in
      match decode_rule () with
      | Error e -> Error e.msg
      | Ok (spec, f) ->
          let* _ = validate categories f in
          Ok spec)
  | Ok s -> (
      match decode ?profile s with
      | Error e -> Error e.msg
      | Ok f ->
          let* f = validate categories f in
          Ok (Plan_constraint.Forall (Filter.lift_slot_constraint f)))

(* Parse any unified planning constraint (infix first, with seamless S-exp fallback). *)
let parse_constraint ?profile categories text =
  let text = String.trim text in
  if text = "" then Error "constraint expression cannot be empty"
  else
    let infix_res =
      let* toks = lex text in
      parse_infix_constraint ?profile categories toks
    in
    match infix_res with
    | Ok spec -> Ok spec
    | Error err ->
        if text.[0] = '(' then
          match parse_sexp_constraint ?profile categories text with
          | Ok spec -> Ok spec
          | Error _ -> Error err
        else Error err

let starts_like_expr text =
  match lex text with
  | Error _ -> true
  | Ok [] -> false
  | Ok (LParen :: _ | Bang :: _) -> true
  | Ok (Word w :: _) ->
      let lw = String.lowercase_ascii w in
      List.mem lw Filter.keywords || List.mem lw Filter.literals
  | Ok _ -> false

let parse ?profile categories text =
  let text = String.trim text in
  if text = "" then Ok (All [])
  else
    match parse_expr ?profile categories text with
    | Ok f -> Ok f
    | Error err ->
        if starts_like_expr text then Error err
        else Ok (Search (Either, text))
