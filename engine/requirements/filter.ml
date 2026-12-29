(* Course predicate language: shared across catalogue filtering, degree rules,
   and unified planning constraints. Orthogonal primitives with shared comparison
   operators (ects, start, end, sem/before/after) and compartmentalized block/core forms. *)
open Course

type field = Code | Name | Either
type status = In | Maybe | Out | Taken
type comparison = Eq | Lt | Le | Gt | Ge

type target =
  | Sem_target of Sem.t
  | Course_target of Code.t

(* Canonical grammar vocabulary shared by parser, highlighter, completion, and help. *)
let keywords =
  [
    "and";
    "or";
    "not";
    "implies";
    "every";
    "any";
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
  ]

let heads =
  [
    "all";
    "any";
    "not";
    "implies";
    "every-slot";
    "any-slot";
    "block";
    "core";
    "is";
    "group";
    "level";
    "section";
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
  ]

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
    "compulsory";
    "in-master";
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
let level_names = [ "BA"; "MA"; "bachelor"; "master" ]
let listed_names = [ "bachelor"; "master"; "minor" ]
let season_names = [ "autumn"; "spring" ]

(* Partition categories into compartmentalized namespaces for completion & help. *)
let strip_prefix prefix s =
  if String.starts_with ~prefix s then
    Some (String.sub s (String.length prefix) (String.length s - String.length prefix))
  else None

let block_names (categories : Category.t list) =
  List.filter_map (fun (c : Category.t) -> strip_prefix "block-" (Category.name c.id)) categories

let core_names (categories : Category.t list) =
  List.filter_map (fun (c : Category.t) -> strip_prefix "core-" (Category.name c.id)) categories

let other_category_names (categories : Category.t list) =
  List.filter_map
    (fun (c : Category.t) ->
      let n = Category.name c.id in
      if String.starts_with ~prefix:"block-" n || String.starts_with ~prefix:"core-" n
      then None
      else Some n)
    categories

type t =
  | Search of field * string
  | Department of string
  | Listed of Course.listed
  | Season of Sem.season
  | Status of status
  | Credits of comparison * int
  | Compulsory
  | Is of Category.id
  | Group of string
  | Level of Category.level
  | Section of string  (** listed in this EPFL section, e.g. SC, IN, NX *)
  | In_section  (** listed in the user's active bachelor/master/minor sections *)
  | In_master  (** placed in a master semester *)
  | On_day of Slot.day  (** has a weekly slot on this day *)
  | Start of comparison * int  (** slot start-hour comparison (De Morgan dual) *)
  | End of comparison * int  (** slot end-hour comparison (De Morgan dual) *)
  | Slot_kind of Slot.kind  (** has a weekly slot of this kind *)
  | Untimed  (** has no weekly timetable slots *)
  | Every_slot of t  (** holds when evaluated against each individual slot *)
  | Any_slot of t  (** holds for at least one individual slot *)
  | Sem_cmp of comparison * target  (** scheduled semester compared to a term or course *)
  | All of t list
  | Any of t list
  | Not of t

let contains needle text =
  let text = String.lowercase_ascii text and n = String.length needle in
  let rec go i =
    i + n <= String.length text && (String.sub text i n = needle || go (i + 1))
  in
  go 0

let status : Course.choice -> status = function
  | Want { sure = true; _ } -> In
  | Want _ -> Maybe
  | Out -> Out
  | Took _ -> Taken

let compare_int = function
  | Eq -> ( = )
  | Lt -> ( < )
  | Le -> ( <= )
  | Gt -> ( > )
  | Ge -> ( >= )

(* Universal for lower/upper bounds (>= / > on start, <= / < on end),
   existential for violations (< / <= on start, > / >= on end) so
   not (start < 9) == (start >= 9) and not (end > 18) == (end <= 18). *)
let match_start op h (slots : Slot.t list) =
  match op with
  | Ge | Gt -> List.for_all (fun (s : Slot.t) -> compare_int op s.start h) slots
  | Lt | Le | Eq -> List.exists (fun (s : Slot.t) -> compare_int op s.start h) slots

let match_end op h (slots : Slot.t list) =
  match op with
  | Le | Lt -> List.for_all (fun (s : Slot.t) -> compare_int op s.stop h) slots
  | Gt | Ge | Eq -> List.exists (fun (s : Slot.t) -> compare_int op s.stop h) slots

let rec has_slot_atom = function
  | On_day _ | Slot_kind _ | Start _ | End _ -> true
  | All fs | Any fs -> List.exists has_slot_atom fs
  | Not f | Every_slot f | Any_slot f -> has_slot_atom f
  | _ -> false

let rec has_universal_bound = function
  | Start ((Ge | Gt), _) | End ((Le | Lt), _) -> true
  | All fs | Any fs -> List.exists has_universal_bound fs
  | Not f | Every_slot f | Any_slot f -> has_universal_bound f
  | _ -> false

let rec is_slot_quantified = function
  | Every_slot _ | Any_slot _ -> true
  | Not f -> is_slot_quantified f
  | _ -> false

(* Lift a constraint predicate over every individual timetable slot when it
   mentions slot properties, so students write [exercises or start >= 10] or
   [(lab or lecture) -> start >= 10] directly without explicit quantifiers. *)
let lift_slot_constraint f =
  if has_slot_atom f && not (is_slot_quantified f) then Every_slot f else f

(* Smart implication: binds per-slot automatically when either side talks about slots. *)
let implies a b =
  let body = Any [ Not a; b ] in
  if (has_slot_atom a || has_slot_atom b) && not (is_slot_quantified a || is_slot_quantified b)
  then Every_slot body
  else body

(* Smart disjunction for infix [A or B]: when mixing a universal time bound
   (e.g. [start >= 10]) with a slot property (e.g. [exercises]), bind per-slot so
   [exercises or start >= 10] behaves identically in filters and constraints. *)
let smart_or fs =
  let body = Any fs in
  if
    List.exists has_universal_bound fs
    && List.exists has_slot_atom fs
    && not (List.exists is_slot_quantified fs)
  then Every_slot body
  else body

(* Smart negation for infix [not (A and B)] when negating a multi-slot conjunction
   like [not (fri and lab)] so it means "no slot is a Friday lab". *)
let smart_not f =
  match f with
  | All fs when List.length fs >= 2 && List.for_all has_slot_atom fs ->
      Every_slot (Not f)
  | _ -> Not f

let target_sem idx = function
  | Sem_target t -> Some t
  | Course_target c -> Option.bind (Code.Map.find_opt c idx) slot

let rec matches ?(idx = Code.Map.empty) (p : Profile.t) f x =
  match f with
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
  | Credits (op, n) -> compare_int op (ects x) n
  | Compulsory -> x.counts.compulsory
  | Is id -> x.counts.id = id
  | Group g -> x.counts.group = Some g
  | Level l -> x.counts.level = l
  | Section s ->
      let s = String.uppercase_ascii s in
      List.exists (fun (r : plan_ref) -> String.uppercase_ascii r.section = s) x.info.plans
  | In_section -> in_program p.program x
  | In_master -> Option.fold ~none:false ~some:(Profile.is_master p) (slot x)
  | On_day d -> List.exists (fun (s : Slot.t) -> s.day = d) x.info.slots
  | Start (op, h) -> match_start op h x.info.slots
  | End (op, h) -> match_end op h x.info.slots
  | Slot_kind k -> List.exists (fun (s : Slot.t) -> s.kind = k) x.info.slots
  | Untimed -> x.info.slots = []
  | Every_slot f ->
      if x.info.slots = [] then matches ~idx p f x
      else
        List.for_all
          (fun s -> matches ~idx p f { x with info = { x.info with slots = [ s ] } })
          x.info.slots
  | Any_slot f ->
      List.exists
        (fun s -> matches ~idx p f { x with info = { x.info with slots = [ s ] } })
        x.info.slots
  | Sem_cmp (op, tgt) -> (
      match (slot x, target_sem idx tgt) with
      | Some a, Some b -> compare_int op (Sem.index a) (Sem.index b)
      | _ -> false)
  | All fs -> List.for_all (fun f -> matches ~idx p f x) fs
  | Any fs -> List.exists (fun f -> matches ~idx p f x) fs
  | Not f -> not (matches ~idx p f x)

(* Sound three-valued Kleene evaluation of a course predicate at a single calendar
   slot (semester, day, [start..stop], optional kind).
   - [Some false] guarantees any course in [sem] with this slot fails [matches].
   - [Some true] guarantees any course in [sem] with this slot satisfies [matches].
   - [None] means the outcome depends on other slots or non-calendar course metadata. *)
let kleene_and vs =
  if List.exists (( = ) (Some false)) vs then Some false
  else if List.for_all (( = ) (Some true)) vs then Some true
  else None

let kleene_or vs =
  if List.exists (( = ) (Some true)) vs then Some true
  else if List.for_all (( = ) (Some false)) vs then Some false
  else None

(* Exact three-valued evaluation inside [Every_slot] / [Any_slot], where all slot
   atoms refer to the single bound slot [(d, start..stop, kind)]. *)
let rec eval_single_slot ?(idx = Code.Map.empty) ?sem ?kind (p : Profile.t)
    (d : Slot.day) ~start ~stop = function
  | On_day d' -> Some (d = d')
  | Slot_kind k -> Option.map (fun k' -> k = k') kind
  | Untimed -> Some false
  | Start (op, h) -> Some (compare_int op start h)
  | End (op, h) -> Some (compare_int op stop h)
  | Sem_cmp (op, tgt) -> (
      match (sem, target_sem idx tgt) with
      | Some a, Some b -> Some (compare_int op (Sem.index a) (Sem.index b))
      | _ -> None)
  | In_master -> Option.map (Profile.is_master p) sem
  | Season s -> Option.map (fun (t : Sem.t) -> t.season = s) sem
  | Every_slot f | Any_slot f ->
      eval_single_slot ~idx ?sem ?kind p d ~start ~stop f
  | Not f -> Option.map not (eval_single_slot ~idx ?sem ?kind p d ~start ~stop f)
  | All fs -> kleene_and (List.map (eval_single_slot ~idx ?sem ?kind p d ~start ~stop) fs)
  | Any fs -> kleene_or (List.map (eval_single_slot ~idx ?sem ?kind p d ~start ~stop) fs)
  | Search _ | Department _ | Listed _ | Status _ | Credits _ | Compulsory | Is _
  | Group _ | Level _ | Section _ | In_section ->
      None

let rec eval_time ?(idx = Code.Map.empty) ?sem ?kind (p : Profile.t) (d : Slot.day)
    ~start ~stop = function
  | On_day d' -> if d = d' then Some true else None
  | Slot_kind k -> (
      match kind with
      | Some k' when k = k' -> Some true
      | _ -> None)
  | Untimed -> (
      match kind with
      | Some _ -> Some false
      | None -> None)
  | Start (op, h) -> (
      match op with
      | Ge | Gt -> if not (compare_int op start h) then Some false else None
      | Lt | Le | Eq -> if compare_int op start h then Some true else None)
  | End (op, h) -> (
      match op with
      | Le | Lt -> if not (compare_int op stop h) then Some false else None
      | Gt | Ge | Eq -> if compare_int op stop h then Some true else None)
  | Every_slot f -> (
      match eval_single_slot ~idx ?sem ?kind p d ~start ~stop f with
      | Some false -> Some false
      | Some true | None -> None)
  | Any_slot f -> (
      match eval_single_slot ~idx ?sem ?kind p d ~start ~stop f with
      | Some true -> Some true
      | Some false | None -> None)
  | Sem_cmp (op, tgt) -> (
      match (sem, target_sem idx tgt) with
      | Some a, Some b -> Some (compare_int op (Sem.index a) (Sem.index b))
      | _ -> None)
  | In_master -> Option.map (Profile.is_master p) sem
  | Season s -> Option.map (fun (t : Sem.t) -> t.season = s) sem
  | Not f -> Option.map not (eval_time ~idx ?sem ?kind p d ~start ~stop f)
  | All fs -> kleene_and (List.map (eval_time ~idx ?sem ?kind p d ~start ~stop) fs)
  | Any fs -> kleene_or (List.map (eval_time ~idx ?sem ?kind p d ~start ~stop) fs)
  | Search _ | Department _ | Listed _ | Status _ | Credits _ | Compulsory | Is _
  | Group _ | Level _ | Section _ | In_section ->
      None

(* Rules, interactive filters, and constraints refer to the same categories. *)
let rec errors categories = function
  | Is id when not (List.exists (fun (c : Category.t) -> c.id = id) categories) ->
      [ "unknown category " ^ Category.name id ]
  | Group g when not (List.exists (fun (c : Category.t) -> c.group = Some g) categories)
    ->
      [ "no category is in group " ^ g ]
  | All fs | Any fs -> List.concat_map (errors categories) fs
  | Not f | Every_slot f | Any_slot f -> errors categories f
  | _ -> []
