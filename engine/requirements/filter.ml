open Course

type field = Code | Name | Either
type status = In | Maybe | Out | Taken
type comparison = Eq | Lt | Le | Gt | Ge

(* Canonical grammar vocabulary shared by parser, highlighter, completion, and help. *)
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
let comparisons = [ ("=", Eq); ("<", Lt); ("<=", Le); (">", Gt); (">=", Ge) ]
let statuses = [ ("in", In); ("maybe", Maybe); ("out", Out); ("taken", Taken) ]
let comparison_names = List.map fst comparisons
let status_names = List.map fst statuses
let level_names = [ "BA"; "MA"; "bachelor"; "master" ]
let listed_names = [ "bachelor"; "master"; "minor" ]
let season_names = [ "autumn"; "spring" ]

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
  | In_master  (** placed in a master semester *)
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

let compare_credits = function
  | Eq -> ( = )
  | Lt -> ( < )
  | Le -> ( <= )
  | Gt -> ( > )
  | Ge -> ( >= )

let rec matches p f x =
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
  | Credits (op, n) -> compare_credits op (ects x) n
  | Compulsory -> x.counts.compulsory
  | Is id -> x.counts.id = id
  | Group g -> x.counts.group = Some g
  | Level l -> x.counts.level = l
  | In_master -> Option.fold ~none:false ~some:(Profile.is_master p) (slot x)
  | All fs -> List.for_all (fun f -> matches p f x) fs
  | Any fs -> List.exists (fun f -> matches p f x) fs
  | Not f -> not (matches p f x)

(* Rules and interactive filters refer to the same user-defined categories. *)
let rec errors categories = function
  | Is id when not (List.exists (fun (c : Category.t) -> c.id = id) categories) ->
      [ "unknown category " ^ Category.name id ]
  | Group g when not (List.exists (fun (c : Category.t) -> c.group = Some g) categories)
    ->
      [ "no category is in group " ^ g ]
  | All fs | Any fs -> List.concat_map (errors categories) fs
  | Not f -> errors categories f
  | _ -> []
