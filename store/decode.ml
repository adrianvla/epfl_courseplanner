(* Decoders: Sexp.t -> ('a, error) result, built from small combinators.
   Every error carries the sub-expression it is about, so the loader can say where it is. *)
open Sexplib0

type error = { at : Sexp.t; msg : string }
type 'a t = Sexp.t -> ('a, error) result

let fail at fmt = Printf.ksprintf (fun msg -> Error { at; msg }) fmt
let ( let* ) = Result.bind
let map f d s = Result.map f (d s)

(* run decoders over a list, stopping at the first error *)
let rec all d = function
  | [] -> Ok []
  | x :: rest ->
      let* y = d x in
      let* ys = all d rest in
      Ok (y :: ys)

let atom : string t = function
  | Sexp.Atom a -> Ok a
  | s -> fail s "expected a single word here"

let of_result at = function
  | Ok v -> Ok v
  | Error msg -> Error { at; msg }

let int s =
  let* a = atom s in
  match int_of_string_opt a with
  | Some n -> Ok n
  | None -> fail s "expected a whole number, got %s" a

let float s =
  let* a = atom s in
  match float_of_string_opt a with
  | Some x -> Ok x
  | None -> fail s "expected a number, got %s" a

let code s =
  let* a = atom s in
  of_result s (Code.of_string a)

let sem s =
  let* a = atom s in
  of_result s (Sem.of_string a)

(* one of a fixed set of words *)
let enum cases s =
  let* a = atom s in
  match List.assoc_opt a cases with
  | Some v -> Ok v
  | None ->
      fail s "expected one of %s, got %s" (String.concat ", " (List.map fst cases)) a

(* (head arg ...) -> head, args *)
let form s =
  match s with
  | Sexp.List (Sexp.Atom head :: args) -> Ok (head, args)
  | _ -> fail s "expected (name ...)"

(* fields of a record written as (field value ...) items, rejecting unknown ones *)
type fields = { items : Sexp.t list; owner : Sexp.t }

let fields ~known owner items =
  let* () =
    all
      (fun item ->
        let* head, _ = form item in
        if List.mem head known then Ok ()
        else
          fail item "unknown field %s (expected one of: %s)" head
            (String.concat " " known))
      items
    |> Result.map ignore
  in
  Ok { items; owner }

let find fs name =
  List.find_map
    (fun item ->
      match item with
      | Sexp.List (Sexp.Atom h :: args) when h = name -> Some (item, args)
      | _ -> None)
    fs.items

(* exactly one value *)
let field fs name d =
  match find fs name with
  | Some (_, [ v ]) -> d v
  | Some (item, _) -> fail item "%s takes exactly one value" name
  | None -> fail fs.owner "missing (%s ...)" name

let field_opt fs name d =
  match find fs name with
  | Some (_, [ v ]) -> Result.map Option.some (d v)
  | Some (item, _) -> fail item "%s takes exactly one value" name
  | None -> Ok None

(* any number of values *)
let field_list fs name d =
  match find fs name with
  | Some (_, vs) -> all d vs
  | None -> Ok []

let flag fs name = Option.is_some (find fs name)
