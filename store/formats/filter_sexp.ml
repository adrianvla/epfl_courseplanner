(* S-expression decoder for rules.sexp and backward-compatible saved edits.sexp. *)
open Sexplib0
open Decode
open Filter

let resolve_target ~profile:_ a =
  let u = String.uppercase_ascii a in
  match Profile.stage_of_string u with
  | Some stg -> Ok (Stage_target stg)
  | None -> (
      match Sem.of_string u with
      | Ok t -> Ok (Sem_target t)
      | Error _ -> (
          match Code.of_string u with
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

(* Single typed scalar literal funnel: every numeric literal carries its unit.
   - Time:    10h, 13h, 13h00, 13:00  (7h..23h)
   - Credits: 6cr, 32cr, 42cr, 6ects  (whole ECTS)
   - Grade:   4.0, 4.25, 5            (dimensionless 1.0..6.0)
   - Count:   4                       (dimensionless integer) *)
type scalar =
  | S_time of int
  | S_credits of int
  | S_number of float * bool

let strip_suffix suf s =
  if String.ends_with ~suffix:suf s then
    Some (String.sub s 0 (String.length s - String.length suf))
  else None

let parse_scalar raw =
  let s = String.lowercase_ascii raw in
  let try_time () =
    match strip_suffix "h" s with
    | Some n -> (
        match int_of_string_opt n with
        | Some h -> Some (Ok (S_time h))
        | None -> Some (Error (Printf.sprintf "invalid time %S (expected e.g. 10h)" raw)))
    | None -> (
        let base =
          match strip_suffix "h00" s with
          | Some _ as x -> x
          | None -> strip_suffix ":00" s
        in
        match base with
        | Some n -> (
            match int_of_string_opt n with
            | Some h -> Some (Ok (S_time h))
            | None ->
                Some (Error (Printf.sprintf "invalid time %S (expected e.g. 10h)" raw)))
        | None -> None)
  in
  let try_credits () =
    let base =
      match strip_suffix "cr" s with
      | Some _ as x -> x
      | None -> strip_suffix "ects" s
    in
    match base with
    | Some n -> (
        match int_of_string_opt n with
        | Some c -> Some (Ok (S_credits c))
        | None ->
            Some
              (Error
                 (Printf.sprintf "credits must be a whole integer (e.g. 6cr), got %S" raw)))
    | None -> None
  in
  match try_time () with
  | Some r -> r
  | None -> (
      match try_credits () with
      | Some r -> r
      | None -> (
          match int_of_string_opt s with
          | Some n -> Ok (S_number (float_of_int n, true))
          | None -> (
              match float_of_string_opt s with
              | Some f -> Ok (S_number (f, false))
              | None -> Error (Printf.sprintf "expected a typed value, got %S" raw))))

let expect_time raw =
  match parse_scalar raw with
  | Ok (S_time h) when h >= 7 && h <= 23 -> Ok h
  | Ok (S_time h) -> Error (Printf.sprintf "time must be between 7h and 23h, got %dh" h)
  | Ok (S_credits c) ->
      Error (Printf.sprintf "expected a time (e.g. 13h), got credits %dcr" c)
  | Ok (S_number _) ->
      Error (Printf.sprintf "expected a time with unit (e.g. %sh), got untyped %s" raw raw)
  | Error e -> Error e

let expect_credits raw =
  match parse_scalar raw with
  | Ok (S_credits c) when c >= 0 -> Ok c
  | Ok (S_credits c) -> Error (Printf.sprintf "credits must be >= 0cr, got %dcr" c)
  | Ok (S_time h) -> Error (Printf.sprintf "expected credits (e.g. 6cr), got time %dh" h)
  | Ok (S_number (_, true)) ->
      Error (Printf.sprintf "expected credits with unit (e.g. %scr), got untyped %s" raw raw)
  | Ok (S_number (_, false)) ->
      Error (Printf.sprintf "credits must be a whole integer with unit (e.g. 22cr), got %s" raw)
  | Error e -> Error e

let expect_count raw =
  match parse_scalar raw with
  | Ok (S_number (f, true)) -> Ok (int_of_float f)
  | Ok (S_time h) -> Error (Printf.sprintf "expected a count (e.g. 4), got time %dh" h)
  | Ok (S_credits c) -> Error (Printf.sprintf "expected a count (e.g. 4), got credits %dcr" c)
  | Ok (S_number (_, false)) -> Error (Printf.sprintf "expected a whole count, got %s" raw)
  | Error e -> Error e

let expect_grade raw =
  match parse_scalar raw with
  | Ok (S_number (g, _)) when g >= 1.0 && g <= 6.0 -> Ok g
  | Ok (S_number (g, _)) ->
      Error (Printf.sprintf "grade must be between 1.0 and 6.0, got %g" g)
  | Ok (S_time h) -> Error (Printf.sprintf "expected a grade (1.0–6.0), got time %dh" h)
  | Ok (S_credits c) -> Error (Printf.sprintf "expected a grade (1.0–6.0), got credits %dcr" c)
  | Error e -> Error e

let lift_scalar check s =
  let* a = atom s in
  match check a with
  | Ok v -> Ok v
  | Error msg -> fail s "%s" msg

let hour = lift_scalar expect_time
(* a share of the grade: 80% (the % is required, so it can't be mistaken for a count) *)
let expect_percent raw =
  let n = String.length raw in
  if n < 2 || raw.[n - 1] <> '%' then Error (Printf.sprintf "expected a percentage (e.g. 80%%), got %s" raw)
  else
    match int_of_string_opt (String.sub raw 0 (n - 1)) with
    | Some p when p >= 0 && p <= 100 -> Ok p
    | _ -> Error (Printf.sprintf "a percentage goes from 0%% to 100%%, got %s" raw)

let credits_val = lift_scalar expect_credits
let percent_val = lift_scalar expect_percent
let grade_val = lift_scalar expect_grade

let target ~profile s =
  let* a = atom s in
  match resolve_target ~profile a with
  | Ok t -> Ok t
  | Error msg -> fail s "%s" msg

let rec decode ?profile : Filter.t Decode.t = function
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
              map (fun n -> Credits (op, n)) credits_val n
          | _ -> fail s "expected (ects OP CREDITS), e.g. (ects >= 4cr)")
      | "exam" -> unary (fun f -> Exam_form f) (enum Assessment.forms)
      | "share" -> (
          match args with
          | [ k; op; n ] ->
              let* k = enum Assessment.kinds k in
              let* op = comparison op in
              map (fun n -> Share (k, op, n)) percent_val n
          | _ -> fail s "expected (share KIND OP PERCENT), e.g. (share final >= 80%%)")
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
      match credits_val n with
      | Ok k when k > 0 -> Ok (Plan_constraint.Max_load k)
      | Ok _ -> Error "max-load must be positive (e.g. max-load 42cr)"
      | Error e -> Error e.msg)
  | _ ->
      let* f = Result.map_error (fun e -> e.msg) (decode ?profile s) in
      let* f = validate categories f in
      Ok (Plan_constraint.Forall (Filter.lift_slot_constraint f))
