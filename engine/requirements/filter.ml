(* Course predicate language: shared across catalogue filtering, degree rules,
   and unified planning constraints.
   Architecture: one AST [t] with tree-path category matching (`Cat "ba/block/*"`)
   and grade predicates (`Grade (>=, 4.0)`), one [LOGIC] functor powering both
   2-valued course matching and 3-valued Kleene slot analysis. *)
open Course

type field = Code | Name | Either
type status = In | Maybe | Out | Taken
type comparison = Eq | Lt | Le | Gt | Ge

type target =
  | Sem_target of Sem.t
  | Stage_target of Profile.stage
  | Course_target of Code.t

(* ── single canonical vocabulary (shared by lexer, parser, highlighter, completion) ── *)
let op_words = [ "and"; "or"; "not"; "implies" ]

let field_words =
  [
    "every";
    "any";
    "every-slot";
    "any-slot";
    "all";
    "cat";
    "block";
    "proped";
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
    "grade";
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
    "exam";
    "share";
  ]

let keywords = op_words @ field_words

let literals =
  [
    "mon";
    "tue";
    "wed";
    "thu";
    "fri";
    "lecture";
    "exercises";
    "lab";
    "in";
    "maybe";
    "out";
    "taken";
    "autumn";
    "spring";
    "BA";
    "MA";
    "hors-plan";
    "compulsory";
    "compensated";
    "graded";
    "in-section";
    "untimed";
  ]

let comparisons = [ ("=", Eq); ("<", Lt); ("<=", Le); (">", Gt); (">=", Ge) ]
let statuses = [ ("in", In); ("maybe", Maybe); ("out", Out); ("taken", Taken) ]
let days = Slot.[ ("mon", Mon); ("tue", Tue); ("wed", Wed); ("thu", Thu); ("fri", Fri) ]
let slot_kinds = Slot.[ ("lecture", Lecture); ("exercises", Exercises); ("lab", Lab) ]
let comparison_names = List.map fst comparisons
let status_names = List.map fst statuses
let day_names = List.map fst days
let slot_kind_names = List.map fst slot_kinds
let level_names = [ "BA"; "MA"; "hors-plan"; "bachelor"; "master" ]
let listed_names = [ "bachelor"; "master"; "minor" ]
let season_names = [ "autumn"; "spring" ]

let strip_prefix prefix s =
  if String.starts_with ~prefix s then
    Some (String.sub s (String.length prefix) (String.length s - String.length prefix))
  else None

let cat_paths (categories : Category.t list) =
  let leaves = List.map (fun (c : Category.t) -> Category.name c.id) categories in
  let parents =
    categories
    |> List.filter_map (fun (c : Category.t) ->
        Option.map (fun p -> p ^ "/*") (Category.parent c.id))
    |> List.sort_uniq String.compare
  in
  ("*" :: parents) @ leaves

let block_names (categories : Category.t list) =
  "*"
  :: List.filter_map
       (fun (c : Category.t) -> strip_prefix "ba/block/" (Category.name c.id))
       categories

let proped_names (categories : Category.t list) =
  "*"
  :: List.filter_map
       (fun (c : Category.t) -> strip_prefix "ba/proped/" (Category.name c.id))
       categories

let core_names (categories : Category.t list) =
  "*"
  :: List.filter_map
       (fun (c : Category.t) -> strip_prefix "ma/core/" (Category.name c.id))
       categories

type t =
  | Search of field * string
  | Department of string
  | Listed of Course.listed
  | Season of Sem.season
  | Status of status
  | Credits of comparison * int
  | Grade of comparison * float
  | Graded
  | Compulsory
  | Compensated
  | Cat of string  (** tree-path glob pattern, e.g. "ba/block/a", "ba/block/*", "ma/core/*", "*" *)
  | Level of Category.level
  | Section of string
  | In_section
  | On_day of Slot.day
  | Start of comparison * int
  | End of comparison * int
  | Slot_kind of Slot.kind
  | Untimed
  | Every_slot of t
  | Any_slot of t
  | Sem_cmp of comparison * target
  | Exam_form of Assessment.form  (** exam written | oral | semester *)
  | Share of Assessment.kind * comparison * int
      (** share final >= 80%: percent of the grade; false when unknown *)
  | All of t list
  | Any of t list
  | Not of t

(* ── generic AST combinators ── *)
let rec exists_atom p = function
  | All fs | Any fs -> List.exists (exists_atom p) fs
  | Not f | Every_slot f | Any_slot f -> exists_atom p f
  | atom -> p atom

let rec collect_atoms f = function
  | All fs | Any fs -> List.concat_map (collect_atoms f) fs
  | Not g | Every_slot g | Any_slot g -> collect_atoms f g
  | atom -> f atom

let has_slot_atom =
  exists_atom (function
    | On_day _ | Slot_kind _ | Start _ | End _ -> true
    | _ -> false)

let has_universal_bound =
  exists_atom (function
    | Start ((Ge | Gt), _) | End ((Le | Lt), _) -> true
    | _ -> false)

let rec is_slot_quantified = function
  | Every_slot _ | Any_slot _ -> true
  | Not f -> is_slot_quantified f
  | _ -> false

let lift_slot_constraint f =
  if has_slot_atom f && not (is_slot_quantified f) then Every_slot f else f

let implies a b =
  let body = Any [ Not a; b ] in
  if (has_slot_atom a || has_slot_atom b) && not (is_slot_quantified a || is_slot_quantified b)
  then Every_slot body
  else body

let smart_or fs =
  let body = Any fs in
  if
    List.exists has_universal_bound fs
    && List.exists has_slot_atom fs
    && not (List.exists is_slot_quantified fs)
  then Every_slot body
  else body

let smart_not f =
  match f with
  | All fs when List.length fs >= 2 && List.for_all has_slot_atom fs -> Every_slot (Not f)
  | _ -> Not f

let errors categories =
  collect_atoms (function
    | Cat pat when Category.matching categories pat = [] ->
        [ "no category matches " ^ pat ]
    | _ -> [])

(* ── LOGIC functor: one evaluator skeleton for 2-valued Bool and 3-valued Kleene ── *)
module type LOGIC = sig
  type t

  val not_ : t -> t
  val and_ : t list -> t
  val or_ : t list -> t
end

module Bool_logic : LOGIC with type t = bool = struct
  type t = bool

  let not_ = not
  let and_ = List.for_all Fun.id
  let or_ = List.exists Fun.id
end

module Kleene_logic : LOGIC with type t = bool option = struct
  type t = bool option

  let not_ = Option.map not

  let and_ vs =
    if List.exists (( = ) (Some false)) vs then Some false
    else if List.for_all (( = ) (Some true)) vs then Some true
    else None

  let or_ vs =
    if List.exists (( = ) (Some true)) vs then Some true
    else if List.for_all (( = ) (Some false)) vs then Some false
    else None
end

module Make_eval (L : LOGIC) = struct
  let rec eval ~quant ~atom = function
    | Not f -> L.not_ (eval ~quant ~atom f)
    | All fs -> L.and_ (List.map (eval ~quant ~atom) fs)
    | Any fs -> L.or_ (List.map (eval ~quant ~atom) fs)
    | Every_slot f -> quant `Every f
    | Any_slot f -> quant `Any f
    | a -> atom a
end

module Eval_bool = Make_eval (Bool_logic)
module Eval_kleene = Make_eval (Kleene_logic)

(* ── shared scalar helpers (single canonical case-insensitive substring check) ── *)
let contains_ci needle text =
  let needle = String.lowercase_ascii needle
  and text = String.lowercase_ascii text in
  let n = String.length needle in
  let rec go i =
    i + n <= String.length text && (String.sub text i n = needle || go (i + 1))
  in
  go 0

let contains = contains_ci

let status : Course.choice -> status = function
  | Want { sure = true; _ } -> In
  | Want _ -> Maybe
  | Out -> Out
  | Took _ -> Taken

let compare_val (type a) (op : comparison) (a : a) (b : a) =
  match op with
  | Eq -> a = b
  | Lt -> a < b
  | Le -> a <= b
  | Gt -> a > b
  | Ge -> a >= b

let compare_float (op : comparison) (a : float) (b : float) =
  match op with
  | Eq -> Float.abs (a -. b) < 1e-9
  | Lt -> a < b -. 1e-9
  | Le -> a <= b +. 1e-9
  | Gt -> a > b +. 1e-9
  | Ge -> a >= b -. 1e-9

let match_start op h (slots : Slot.t list) =
  match op with
  | Ge | Gt -> List.for_all (fun (s : Slot.t) -> compare_val op s.start h) slots
  | Lt | Le | Eq -> List.exists (fun (s : Slot.t) -> compare_val op s.start h) slots

let match_end op h (slots : Slot.t list) =
  match op with
  | Le | Lt -> List.for_all (fun (s : Slot.t) -> compare_val op s.stop h) slots
  | Gt | Ge | Eq -> List.exists (fun (s : Slot.t) -> compare_val op s.stop h) slots

let target_sem p idx = function
  | Sem_target t -> Some t
  | Stage_target stg -> Profile.of_tag p (Profile.stage_to_string stg)
  | Course_target c -> Option.bind (Code.Map.find_opt c idx) slot

(* ── 2-valued course evaluation (catalogue filter, degree rules, constraints) ── *)
let rec matches ?(idx = Code.Map.empty) ?(grades = Code.Map.empty) (p : Profile.t) f x =
  let with_slot s = { x with info = { x.info with slots = [ s ] } } in
  let quant mode g =
    match mode with
    | `Every ->
        if x.info.slots = [] then matches ~idx ~grades p g x
        else List.for_all (fun s -> matches ~idx ~grades p g (with_slot s)) x.info.slots
    | `Any -> List.exists (fun s -> matches ~idx ~grades p g (with_slot s)) x.info.slots
  in
  let atom = function
    | Search (field, query) ->
        let has = contains (String.lowercase_ascii query) in
        (field <> Name && has (Code.to_string (code x)))
        || (field <> Code && has x.info.name)
    | Department d ->
        String.starts_with
          ~prefix:(String.uppercase_ascii d ^ "-")
          (Code.to_string (code x))
    | Listed l -> List.mem l x.info.listed
    | Season s -> List.mem s x.info.offer.seasons
    | Status s -> status x.choice = s
    | Credits (op, n) -> compare_val op (ects x) n
    | Grade (op, g) -> (
        match Code.Map.find_opt (code x) grades with
        | Some actual -> compare_float op (Grade.value actual) g
        | None -> false)
    | Graded -> Code.Map.mem (code x) grades
    | Compulsory -> x.counts.compulsory
    | Compensated -> x.counts.compensated
    | Cat pat -> Category.matches_pattern pat x.counts.id
    | Level l -> x.counts.level = l
    | Section s ->
        let s = String.uppercase_ascii s in
        List.exists (fun (r : plan_ref) -> String.uppercase_ascii r.section = s) x.info.plans
    | In_section -> in_program p.program x
    | On_day d -> List.exists (fun (s : Slot.t) -> s.day = d) x.info.slots
    | Start (op, h) -> match_start op h x.info.slots
    | End (op, h) -> match_end op h x.info.slots
    | Slot_kind k -> List.exists (fun (s : Slot.t) -> s.kind = k) x.info.slots
    | Untimed -> x.info.slots = []
    | Sem_cmp (op, tgt) -> (
        match (slot x, target_sem p idx tgt) with
        | Some a, Some b -> compare_val op (Sem.index a) (Sem.index b)
        | _ -> false)
    | Exam_form f -> (
        match x.info.about.assessment with
        | Some { exam = Some e; _ } -> e.form = f
        | _ -> false)
    | Share (k, op, n) -> (
        match Option.bind x.info.about.assessment (Assessment.share k) with
        | Some s -> compare_val op s n
        | None -> false)
    | All _ | Any _ | Not _ | Every_slot _ | Any_slot _ -> false
  in
  Eval_bool.eval ~quant ~atom f

(* ── 3-valued Kleene calendar-slot evaluation ── *)
let shared_sem_atom ~idx ?sem p = function
  | Sem_cmp (op, tgt) -> (
      match (sem, target_sem p idx tgt) with
      | Some a, Some b -> Some (compare_val op (Sem.index a) (Sem.index b))
      | _ -> None)
  | Season s -> Option.map (fun (t : Sem.t) -> t.season = s) sem
  | _ -> None

let rec eval_single_slot ~idx ?sem ?kind p d ~start ~stop f =
  let quant _ g = eval_single_slot ~idx ?sem ?kind p d ~start ~stop g in
  let atom = function
    | On_day d' -> Some (d = d')
    | Slot_kind k -> Option.map (fun k' -> k = k') kind
    | Untimed -> Some false
    | Start (op, h) -> Some (compare_val op start h)
    | End (op, h) -> Some (compare_val op stop h)
    | a -> shared_sem_atom ~idx ?sem p a
  in
  Eval_kleene.eval ~quant ~atom f

let eval_time ?(idx = Code.Map.empty) ?sem ?kind (p : Profile.t) (d : Slot.day)
    ~start ~stop f =
  let quant mode g =
    match (mode, eval_single_slot ~idx ?sem ?kind p d ~start ~stop g) with
    | `Every, Some false -> Some false
    | `Any, Some true -> Some true
    | _ -> None
  in
  let atom = function
    | On_day d' -> if d = d' then Some true else None
    | Slot_kind k -> (
        match kind with
        | Some k' when k = k' -> Some true
        | _ -> None)
    | Untimed -> Option.map (fun _ -> false) kind
    | Start ((Ge | Gt) as op, h) -> if not (compare_val op start h) then Some false else None
    | Start (op, h) -> if compare_val op start h then Some true else None
    | End ((Le | Lt) as op, h) -> if not (compare_val op stop h) then Some false else None
    | End (op, h) -> if compare_val op stop h then Some true else None
    | a -> shared_sem_atom ~idx ?sem p a
  in
  Eval_kleene.eval ~quant ~atom f

(* ── canonical infix pretty-printer ── *)
let comp_to_string = function
  | Eq -> "="
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="

let target_to_string = function
  | Sem_target t -> Sem.to_string t
  | Stage_target stg -> Profile.stage_to_string stg
  | Course_target c -> Code.to_string c

let rec to_infix = function
  | Search (Either, q) -> Printf.sprintf "search %S" q
  | Search (Code, q) -> "code " ^ q
  | Search (Name, q) -> Printf.sprintf "name %S" q
  | Department d -> "dept " ^ d
  | Listed In_bachelor -> "listed bachelor"
  | Listed In_master -> "listed master"
  | Listed In_minor -> "listed minor"
  | Season Sem.Autumn -> "autumn"
  | Season Sem.Spring -> "spring"
  | Status In -> "in"
  | Status Maybe -> "maybe"
  | Status Out -> "out"
  | Status Taken -> "taken"
  | Credits (op, n) -> Printf.sprintf "ects %s %dcr" (comp_to_string op) n
  | Grade (op, g) -> Printf.sprintf "grade %s %s" (comp_to_string op) (Grade.show_gpa g)
  | Graded -> "graded"
  | Compulsory -> "compulsory"
  | Compensated -> "compensated"
  | Cat pat -> pat
  | Level Category.Bachelor -> "BA"
  | Level Category.Master -> "MA"
  | Level Category.Extra -> "hors-plan"
  | Section s -> "section " ^ s
  | In_section -> "in-section"
  | On_day d -> String.lowercase_ascii (Slot.day_name d)
  | Start (op, h) -> Printf.sprintf "start %s %dh" (comp_to_string op) h
  | End (op, h) -> Printf.sprintf "end %s %dh" (comp_to_string op) h
  | Slot_kind Slot.Lecture -> "lecture"
  | Slot_kind Slot.Exercises -> "exercises"
  | Slot_kind Slot.Lab -> "lab"
  | Untimed -> "untimed"
  | Every_slot f -> Printf.sprintf "every (%s)" (to_infix f)
  | Any_slot f -> Printf.sprintf "any (%s)" (to_infix f)
  | Sem_cmp (Lt, tgt) -> "before " ^ target_to_string tgt
  | Sem_cmp (Gt, tgt) -> "after " ^ target_to_string tgt
  | Sem_cmp (op, tgt) ->
      Printf.sprintf "sem %s %s" (comp_to_string op) (target_to_string tgt)
  | Exam_form f -> "exam " ^ Assessment.form_name f
  | Share (k, op, n) ->
      Printf.sprintf "share %s %s %d%%" (Assessment.kind_name k) (comp_to_string op) n
  | Not f -> "not (" ^ to_infix f ^ ")"
  | All fs -> String.concat " and " (List.map to_infix fs)
  | Any fs -> String.concat " or " (List.map to_infix fs)
