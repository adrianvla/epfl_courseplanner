(* Shared grammar for degree rules and the catalogue. Only the interactive
   entry point treats unparenthesized free text as a search. *)
open Sexplib0
open Decode
open Filter

let level s =
  let* a = atom s in
  match String.lowercase_ascii a with
  | "ba" | "bachelor" -> Ok Category.Bachelor
  | "ma" | "master" -> Ok Category.Master
  | _ -> fail s "expected BA (bachelor) or MA (master)"

let comparison = enum [ ("=", Eq); ("<", Lt); ("<=", Le); (">", Gt); (">=", Ge) ]
let status = enum [ ("in", In); ("maybe", Maybe); ("out", Out); ("taken", Taken) ]

let rec decode : Filter.t Decode.t = function
  | Sexp.Atom "in-master" -> Ok In_master
  | Sexp.Atom "compulsory" -> Ok Compulsory
  | Sexp.Atom a as s -> fail s "expected a filter, got %s. Try (search %s)" a a
  | s -> (
      let* head, args = form s in
      let unary make d =
        match args with
        | [ a ] -> map make d a
        | _ -> fail s "%s takes one argument" head
      in
      match head with
      | "is" -> unary (fun c -> Is (Category.Id c)) atom
      | "group" -> unary (fun g -> Group g) atom
      | "level" -> unary (fun l -> Level l) level
      | "department" -> unary (fun d -> Department d) atom
      | "listed" -> unary (fun l -> Listed l) Catalog_format.listed
      | "season" -> unary (fun v -> Season v) Catalog_format.season
      | "status" -> unary (fun v -> Status v) status
      | "search" -> unary (fun v -> Search (Either, v)) atom
      | "code" -> unary (fun v -> Search (Code, v)) atom
      | "name" -> unary (fun v -> Search (Name, v)) atom
      | "ects" -> (
          match args with
          | [ op; n ] ->
              let* op = comparison op in
              map (fun n -> Credits (op, n)) int n
          | _ -> fail s "expected (ects OP N), e.g. (ects >= 4)")
      | "all" -> Result.map (fun fs -> All fs) (all decode args)
      | "any" -> Result.map (fun fs -> Any fs) (all decode args)
      | "not" -> unary (fun f -> Not f) decode
      | _ -> fail s "unknown filter %s" head)

let parse categories text =
  let text = String.trim text in
  if text = "" then Ok (All [])
  else if text.[0] <> '(' && text <> "in-master" && text <> "compulsory" then
    Ok (Search (Either, text))
  else
    match Parsexp.Single.parse_string text with
    | Error e ->
        Error
          (Printf.sprintf "Column %d: %s"
             ((Parsexp.Parse_error.position e).col + 1)
             (Parsexp.Parse_error.message e))
    | Ok s -> (
        let* f = Result.map_error (fun e -> e.msg) (decode s) in
        match Filter.errors categories f with
        | [] -> Ok f
        | msg :: _ -> Error msg)
