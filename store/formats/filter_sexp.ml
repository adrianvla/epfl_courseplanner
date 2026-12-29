(* S-expression decoder for rules.sexp and backward-compatible saved edits.sexp. *)
open Sexplib0
open Decode
open Filter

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

let block_pat b =
  let b = String.lowercase_ascii b in
  if String.starts_with ~prefix:"ba/block/" b then b
  else if String.starts_with ~prefix:"block-" b then
    "ba/block/" ^ String.sub b 6 (String.length b - 6)
  else "ba/block/" ^ b

let proped_pat p =
  let p = String.lowercase_ascii p in
  if String.starts_with ~prefix:"ba/proped/" p then p
  else if String.starts_with ~prefix:"proped-" p then
    "ba/proped/" ^ String.sub p 7 (String.length p - 7)
  else "ba/proped/" ^ p

let core_pat c =
  let c = String.lowercase_ascii c in
  if String.starts_with ~prefix:"ma/core/" c then c
  else if String.starts_with ~prefix:"core-" c then
    "ma/core/" ^ String.sub c 5 (String.length c - 5)
  else "ma/core/" ^ c

let cat_pat s =
  if String.contains s '/' || String.contains s '*' then String.lowercase_ascii s
  else Category.normalize_legacy s

let validate categories f =
  match Filter.errors categories f with
  | [] -> Ok f
  | msg :: _ -> Error msg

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

let grade_val s =
  let* g = float s in
  if g < 1.0 || g > 6.0 then fail s "expected a grade between 1.0 and 6.0" else Ok g

let target ~profile s =
  let* a = atom s in
  match resolve_target ~profile a with
  | Ok t -> Ok t
  | Error msg -> fail s "%s" msg

let rec decode ?profile : Filter.t Decode.t = function
  | Sexp.Atom "in-master" -> Ok In_master
  | Sexp.Atom "in-section" -> Ok In_section
  | Sexp.Atom "compulsory" -> Ok Compulsory
  | Sexp.Atom "compensated" -> Ok Compensated
  | Sexp.Atom "graded" -> Ok Graded
  | Sexp.Atom "untimed" -> Ok Untimed
  | Sexp.Atom a when String.contains a '/' || a = "*" || a = "**" -> Ok (Cat (cat_pat a))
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
      | "cat" | "is" -> unary (fun p -> Cat (cat_pat p)) atom
      | "block" -> unary (fun b -> Cat (block_pat b)) atom
      | "proped" -> unary (fun p -> Cat (proped_pat p)) atom
      | "core" -> (
          match args with
          | [] -> Ok (Cat "ma/core/*")
          | [ a ] -> map (fun c -> Cat (core_pat c)) atom a
          | _ -> fail s "core takes at most one argument")
      | "group" ->
          unary
            (fun g ->
              if String.lowercase_ascii g = "core" then Cat "ma/core/*"
              else Cat ("*/" ^ String.lowercase_ascii g ^ "/*"))
            atom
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
      | "grade" -> (
          match args with
          | [ op; g ] ->
              let* op = comparison op in
              map (fun g -> Grade (op, g)) grade_val g
          | _ -> fail s "expected (grade OP VALUE), e.g. (grade >= 4.0)")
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
          | _ -> fail s "implies takes two filters")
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

let parse_raw text =
  match Parsexp.Single.parse_string text with
  | Ok s -> Ok s
  | Error e ->
      Error
        (Printf.sprintf "Column %d: %s"
           ((Parsexp.Parse_error.position e).col + 1)
           (Parsexp.Parse_error.message e))

let parse_expr ?profile categories text =
  let* s = parse_raw text in
  let* f = Result.map_error (fun e -> e.msg) (decode ?profile s) in
  validate categories f

let parse_constraint ?profile categories text =
  let* s = parse_raw text in
  match s with
  | Sexp.Atom "prereqs-met" -> Ok Plan_constraint.Prereqs_met
  | Sexp.Atom "recommended-met" -> Ok Plan_constraint.Recommended_met
  | Sexp.Atom "offered" -> Ok Plan_constraint.Offered
  | Sexp.Atom "no-clash" | Sexp.List [ Sexp.Atom "no-clash" ] ->
      Ok (Plan_constraint.No_clash (Filter.All []))
  | Sexp.List [ Sexp.Atom "no-clash"; f ] ->
      let* pred = Result.map_error (fun e -> e.msg) (decode ?profile f) in
      let* pred = validate categories pred in
      Ok (Plan_constraint.No_clash pred)
  | Sexp.List (Sexp.Atom "prefer" :: (_ :: _ as fs)) -> (
      let* preds = Result.map_error (fun e -> e.msg) (all (decode ?profile) fs) in
      match List.concat_map (Filter.errors categories) preds with
      | [] -> Ok (Plan_constraint.Prefer preds)
      | msg :: _ -> Error msg)
  | Sexp.List [ Sexp.Atom "max-load"; n ] -> (
      match int n with
      | Ok k when k > 0 -> Ok (Plan_constraint.Max_load k)
      | Ok _ -> Error "max-load must be positive"
      | Error e -> Error e.msg)
  | Sexp.List [ Sexp.Atom (("at-least" | "at-most") as b); n; m ] ->
      let decode_rule () =
        let dir = if b = "at-least" then Rules.At_least else Rules.At_most in
        let* head, args = form m in
        match (b, n, head, args) with
        | "at-least", Sexp.Atom ("all" | "target"), "ects", [ f ] ->
            let* f = decode ?profile f in
            Ok (Plan_constraint.Degree_rule (Rules.Target_ects f), f)
        | _, _, "ects", [ f ] ->
            let* limit = int n in
            let* f = decode ?profile f in
            Ok (Plan_constraint.Degree_rule (Rules.Ects_bound { dir; limit; filter = f }), f)
        | _, _, "distinct", [ f ] ->
            let* limit = int n in
            let* f = decode ?profile f in
            Ok
              ( Plan_constraint.Degree_rule (Rules.Distinct_bound { dir; limit; filter = f }),
                f )
        | _, _, "avg", [ f ] ->
            let* limit = float n in
            let* f = decode ?profile f in
            Ok (Plan_constraint.Degree_rule (Rules.Avg_bound { dir; limit; filter = f }), f)
        | _ -> fail m "expected (ects FILTER), (distinct FILTER), or (avg FILTER)"
      in
      let* spec, f = Result.map_error (fun e -> e.msg) (decode_rule ()) in
      let* _ = validate categories f in
      Ok spec
  | _ ->
      let* f = Result.map_error (fun e -> e.msg) (decode ?profile s) in
      let* f = validate categories f in
      Ok (Plan_constraint.Forall (Filter.lift_slot_constraint f))
