(* Unit-typed infix grammar for catalogue filters and unified constraints:
     exercises or start >= 10h
     (lab or lecture) -> start >= 10h
     ba/block/*   ·   ma/core/*   ·   grade >= 4.0   ·   ects >= 6cr
     avg ba/block/* >= 4.0   ·   ects * >= target   ·   ects ma/core/* >= 32cr
     max-load 42cr  ·  no-clash (not exercises)  ·  prefer lecture > lab > exercises
   Delegates S-expression file decoding and typed scalar parsing to Filter_sexp. *)
open Decode
open Filter

let decode = Filter_sexp.decode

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
  let rec convert acc = function
    | [] -> Ok (List.rev acc)
    | { Expr_lexer.kind = Space; _ } :: rest -> convert acc rest
    | { kind = Open; _ } :: rest -> convert (LParen :: acc) rest
    | { kind = Close; _ } :: rest -> convert (RParen :: acc) rest
    | { kind = String_literal; word; _ } :: rest -> (
        match Expr_lexer.unquote word with
        | Ok s -> convert (Str s :: acc) rest
        | Error e -> Error e)
    | { kind = Op; word; _ } :: rest -> (
        match String.lowercase_ascii word with
        | "->" | "=>" -> convert (Arrow :: acc) rest
        | "!" -> convert (Bang :: acc) rest
        | "&&" | "&" -> convert (And_op :: acc) rest
        | "||" | "|" -> convert (Or_op :: acc) rest
        | "=" -> convert (Cmp Eq :: acc) rest
        | "<=" -> convert (Cmp Le :: acc) rest
        | "<" -> convert (Cmp Lt :: acc) rest
        | ">=" -> convert (Cmp Ge :: acc) rest
        | ">" -> convert (Cmp Gt :: acc) rest
        | _ -> convert (Word word :: acc) rest)
    | { word; _ } :: rest -> convert (Word word :: acc) rest
  in
  convert [] (Expr_lexer.tokens text)

let parse_typed what check = function
  | Word s :: rest -> (
      match check s with
      | Ok v -> Ok (v, rest)
      | Error msg -> Error msg)
  | _ -> Error ("expected " ^ what)

let parse_time_word = parse_typed "a time (e.g. 10h)" Filter_sexp.expect_time
let parse_credits_word = parse_typed "credits (e.g. 6cr)" Filter_sexp.expect_credits
let parse_count_word = parse_typed "a count (e.g. 4)" Filter_sexp.expect_count
let parse_grade_word = parse_typed "a grade (1.0–6.0)" Filter_sexp.expect_grade
let parse_percent_word = parse_typed "a percentage (e.g. 80%)" Filter_sexp.expect_percent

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

let seasons = [ ("autumn", Sem.Autumn); ("spring", Sem.Spring) ]

let levels =
  [
    ("ba", Category.Bachelor);
    ("bachelor", Category.Bachelor);
    ("ma", Category.Master);
    ("master", Category.Master);
    ("hors-plan", Category.Extra);
    ("hp", Category.Extra);
    ("extra", Category.Extra);
  ]

let listed_values =
  [ ("bachelor", Course.In_bachelor); ("master", Course.In_master); ("minor", Course.In_minor) ]

let bare_literals =
  List.map (fun (k, d) -> (k, On_day d)) Filter.days
  @ List.map (fun (k, s) -> (k, Slot_kind s)) Filter.slot_kinds
  @ List.map (fun (k, st) -> (k, Status st)) Filter.statuses
  @ List.map (fun (k, s) -> (k, Season s)) seasons
  @ List.map (fun (k, l) -> (k, Level l)) levels
  @ [
      ("in-section", In_section);
      ("compulsory", Compulsory);
      ("compensated", Compensated);
      ("graded", Graded);
      ("untimed", Untimed);
    ]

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
        match List.assoc_opt w bare_literals with
        | Some lit -> Ok (lit, rest)
        | None when String.contains raw '/' || raw = "*" || raw = "**" ->
            Ok (Cat (Filter_sexp.cat_pat raw), rest)
        | None -> (
            let cmp_field parse_val mk =
              let* op, rest = parse_cmp rest in
              let* v, rest = parse_val rest in
              Ok (mk op v, rest)
            in
            let word_field mk =
              let* v, rest = take_word (skip_eq rest) in
              Ok (mk v, rest)
            in
            match w with
            | "start" -> cmp_field parse_time_word (fun op h -> Start (op, h))
            | "end" -> cmp_field parse_time_word (fun op h -> End (op, h))
            | "ects" -> cmp_field parse_credits_word (fun op n -> Credits (op, n))
            | "grade" -> cmp_field parse_grade_word (fun op g -> Grade (op, g))
            | "sem" ->
                let* op, rest = parse_cmp rest in
                let* s, rest = take_word rest in
                let* t = Filter_sexp.resolve_target ~profile s in
                Ok (Sem_cmp (op, t), rest)
            | "before" ->
                let* s, rest = take_word rest in
                let* t = Filter_sexp.resolve_target ~profile s in
                Ok (Sem_cmp (Lt, t), rest)
            | "after" ->
                let* s, rest = take_word rest in
                let* t = Filter_sexp.resolve_target ~profile s in
                Ok (Sem_cmp (Gt, t), rest)
            | "cat" | "is" -> word_field (fun p -> Cat (Filter_sexp.cat_pat p))
            | "block" -> word_field (fun b -> Cat (Filter_sexp.block_pat b))
            | "proped" -> word_field (fun p -> Cat (Filter_sexp.proped_pat p))
            | "core" -> (
                match rest with
                | Cmp Eq :: Word c :: rest' -> Ok (Cat (Filter_sexp.core_pat c), rest')
                | Word c :: rest'
                  when List.mem (String.lowercase_ascii c) core_names
                       || String.starts_with ~prefix:"core-" (String.lowercase_ascii c) ->
                    Ok (Cat (Filter_sexp.core_pat c), rest')
                | _ -> Ok (Cat "ma/core/*", rest))
            | "group" ->
                word_field (fun g ->
                    if String.lowercase_ascii g = "core" then Cat "ma/core/*"
                    else Cat ("*/" ^ String.lowercase_ascii g ^ "/*"))
            | "section" -> word_field (fun sec -> Section sec)
            | "dept" | "department" -> word_field (fun d -> Department d)
            | "code" -> word_field (fun v -> Search (Code, v))
            | "name" -> word_field (fun v -> Search (Name, v))
            | "search" -> word_field (fun v -> Search (Either, v))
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
                let* s, rest = parse_enum "season" seasons rest in
                Ok (Season s, rest)
            | "level" ->
                let* l, rest = parse_enum "level" levels rest in
                Ok (Level l, rest)
            | "listed" ->
                let* l, rest = parse_enum "listed" listed_values rest in
                Ok (Listed l, rest)
            | "exam" ->
                let* f, rest = parse_enum "exam form" Assessment.forms rest in
                Ok (Exam_form f, rest)
            | "share" ->
                let* k, rest = parse_enum "graded part" Assessment.kinds rest in
                let* op, rest = parse_cmp rest in
                let* n, rest = parse_percent_word rest in
                Ok (Share (k, op, n), rest)
            | _ -> Error (Printf.sprintf "unknown term %S" raw)))
    | [] -> Error "unexpected end of expression"
    | RParen :: _ -> Error "unexpected ')'"
    | Bang :: _ -> Error "unexpected '!'"
    | Arrow :: _ -> Error "expected expression before '->'"
    | And_op :: _ -> Error "expected expression before 'and'"
    | Or_op :: _ -> Error "expected expression before 'or'"
    | Cmp _ :: _ -> Error "expected a field (start, end, ects, grade, sem) before comparison"
  in
  let* f, rest = parse_implies tokens in
  match rest with
  | [] -> Ok f
  | Word w :: _ -> Error (Printf.sprintf "unexpected %S (missing 'and' or 'or'?)" w)
  | _ -> Error "unexpected trailing tokens"

(* Split a token stream at the first depth-0 comparison operator (`=`, `<`, `<=`, `>`, `>=`). *)
let split_top_cmp tokens =
  let rec go depth acc = function
    | [] -> None
    | Cmp op :: rest when depth = 0 -> Some (List.rev acc, op, rest)
    | LParen :: rest -> go (depth + 1) (LParen :: acc) rest
    | RParen :: rest -> go (max 0 (depth - 1)) (RParen :: acc) rest
    | tk :: rest -> go depth (tk :: acc) rest
  in
  go 0 [] tokens

let parse_measure_rule ?profile categories kind rest =
  let parsed_valid toks =
    let* f = parse_infix_expr ?profile categories toks in
    Filter_sexp.validate categories f
  in
  match split_top_cmp rest with
  | None -> Error (Printf.sprintf "expected: %s (EXPR) OP LIMIT" kind)
  | Some ([], _, _) -> Error (Printf.sprintf "expected a filter after %s" kind)
  | Some (expr_toks, op, rhs) -> (
      let* filter = parsed_valid expr_toks in
      match (kind, op, rhs) with
      | "ects", Filter.Ge, [ Word ("target" | "all") ] -> Ok (Rules.Target_ects filter)
      | _, _, [ Word ("target" | "all") ] ->
          Error "target/all is only valid with: ects (EXPR) >= target"
      | "ects", _, _ ->
          let* limit, trailing = parse_credits_word rhs in
          if trailing <> [] then Error "unexpected tokens after ECTS limit"
          else Ok (Rules.Ects { filter; op; limit })
      | "distinct", _, _ ->
          let* limit, trailing = parse_count_word rhs in
          if trailing <> [] then Error "unexpected tokens after distinct limit"
          else Ok (Rules.Distinct { filter; op; limit })
      | "avg", _, _ ->
          let* limit, trailing = parse_grade_word rhs in
          if trailing <> [] then Error "unexpected tokens after average limit"
          else Ok (Rules.Avg { filter; op; limit })
      | _ -> Error ("unknown measure " ^ kind))

let parse_rule_spec ?profile categories text =
  let text = String.trim text in
  if text = "" then Error "rule expression cannot be empty"
  else
    let* tokens = lex text in
    match tokens with
    | Word (("ects" | "distinct" | "avg") as kind) :: rest ->
        parse_measure_rule ?profile categories kind rest
    | _ -> Error "expected: ects|distinct|avg (EXPR) OP LIMIT"

let parse_infix_constraint ?profile categories tokens =
  let parsed_valid toks =
    let* f = parse_infix_expr ?profile categories toks in
    Filter_sexp.validate categories f
  in
  match tokens with
  | [ Word "prereqs-met" ] -> Ok Plan_constraint.Prereqs_met
  | [ Word "recommended-met" ] -> Ok Plan_constraint.Recommended_met
  | [ Word "offered" ] -> Ok Plan_constraint.Offered
  | [ Word "no-clash" ] -> Ok (Plan_constraint.No_clash (Filter.All []))
  | Word "no-clash" :: expr_toks ->
      let* f = parsed_valid expr_toks in
      Ok (Plan_constraint.No_clash f)
  | Word "prefer" :: rest ->
      let rec split_gt depth cur acc = function
        | [] -> List.rev (List.rev cur :: acc)
        | Cmp Gt :: tl when depth = 0 -> split_gt 0 [] (List.rev cur :: acc) tl
        | LParen :: tl -> split_gt (depth + 1) (LParen :: cur) acc tl
        | RParen :: tl -> split_gt (max 0 (depth - 1)) (RParen :: cur) acc tl
        | tk :: tl -> split_gt depth (tk :: cur) acc tl
      in
      let groups = split_gt 0 [] [] rest |> List.filter (fun g -> g <> []) in
      if groups = [] then Error "expected: prefer A > B > C (e.g. prefer lecture > lab > exercises)"
      else
        let rec parse_all acc = function
          | [] -> Ok (Plan_constraint.Prefer (List.rev acc))
          | g :: tl ->
              let* f = parsed_valid g in
              parse_all (f :: acc) tl
        in
        parse_all [] groups
  | Word "max-load" :: rest -> (
      let rest = match rest with (Cmp Eq | Cmp Le) :: r -> r | r -> r in
      match parse_credits_word rest with
      | Ok (k, []) when k > 0 -> Ok (Plan_constraint.Max_load k)
      | Ok (_, []) -> Error "max-load must be positive (e.g. max-load 42cr)"
      | Ok _ -> Error "expected: max-load Ncr"
      | Error e -> Error e)
  | Word (("ects" | "distinct" | "avg") as kind) :: (tk :: _ as rest)
    when (match tk with Cmp _ -> false | _ -> true) ->
      let* spec = parse_measure_rule ?profile categories kind rest in
      Ok (Plan_constraint.Degree_rule spec)
  | _ ->
      let* f = parsed_valid tokens in
      Ok (Plan_constraint.Forall (Filter.lift_slot_constraint f))

let with_sexp_fallback ~empty_msg ~infix ~sexp text =
  let text = String.trim text in
  if text = "" then Error empty_msg
  else
    match
      let* toks = lex text in
      infix toks
    with
    | Ok v -> Ok v
    | Error err ->
        if text.[0] = '(' then
          match sexp text with
          | Ok v -> Ok v
          | Error _ -> Error err
        else Error err

let parse_expr ?profile categories =
  with_sexp_fallback ~empty_msg:"expression cannot be empty"
    ~infix:(fun toks ->
      let* f = parse_infix_expr ?profile categories toks in
      Filter_sexp.validate categories f)
    ~sexp:(Filter_sexp.parse_expr ?profile categories)

let parse_constraint ?profile categories =
  with_sexp_fallback ~empty_msg:"constraint expression cannot be empty"
    ~infix:(parse_infix_constraint ?profile categories)
    ~sexp:(Filter_sexp.parse_constraint ?profile categories)

let starts_like_expr text =
  match lex text with
  | Error _ -> true
  | Ok [] -> false
  | Ok (LParen :: _ | Bang :: _) -> true
  | Ok (Word w :: _) ->
      let lw = String.lowercase_ascii w in
      List.mem lw Filter.keywords
      || List.mem lw Filter.literals
      || String.contains w '/'
      || w = "*"
      || w = "**"
  | Ok _ -> false

let parse ?profile categories text =
  let text = String.trim text in
  if text = "" then Ok (All [])
  else
    match parse_expr ?profile categories text with
    | Ok f -> Ok f
    | Error err ->
        if starts_like_expr text then Error err else Ok (Search (Either, text))
