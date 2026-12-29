open Sexplib0
open Decode
open Document
open Catalog_format

(* ── plan.sexp ── *)
type mine = {
  c : Code.t;
  at : Sexp.t;
  counts : string option;
  ch : Course.choice option;
  rating : float option;
  not_before : (Sem.t * Sexp.t) option;
}

type plan_item =
  | Local of entry
  | Entry of mine
  | Note of Code.t * string
  | Edge of Prereq.edge * Sexp.t
  | Assume of Code.t list
  | Question of string * string

let choice s =
  match s with
  | Sexp.Atom "want" -> Ok (Course.Want { sure = true; pin = None })
  | Sexp.Atom "maybe" -> Ok (Course.Want { sure = false; pin = None })
  | Sexp.Atom "out" -> Ok Course.Out
  | Sexp.List [ Sexp.Atom "want-at"; t ] ->
      map (fun t -> Course.Want { sure = true; pin = Some t }) sem t
  | Sexp.List [ Sexp.Atom "maybe-at"; t ] ->
      map (fun t -> Course.Want { sure = false; pin = Some t }) sem t
  | Sexp.List [ Sexp.Atom "took"; t; e ] ->
      let* t = sem t in
      let* e =
        enum Course.[ ("passed", Passed); ("pending", Pending); ("failed", Failed) ] e
      in
      Ok (Course.Took (t, e))
  | _ ->
      fail s
        "expected want, maybe, out, (want-at A28), (maybe-at A28) or (took A26 \
         passed|pending|failed)"

let plan_doc ~profile doc =
  let edge kind args s =
    match args with
    | after :: (_ :: _ as befores) ->
        let* after = code after in
        let* groups =
          all
            (function
              | Sexp.List cs -> all code cs
              | c -> map (fun c -> [ c ]) code c)
            befores
        in
        Ok (List.map (fun before -> Edge (Prereq.{ before; after; kind }, s)) groups)
    | _ -> fail s "expected (requires COURSE PREREQUISITE ...)"
  in
  let decode s =
    let* head, args = form s in
    match head with
    | "local" -> map (fun e -> [ Local e ]) (course_info ~known:"local") s
    | "course" -> (
        match args with
        | c :: items ->
            let* c = code c in
            let counts = ref None
            and ch = ref None
            and rating = ref None
            and not_before = ref None in
            let* () =
              all
                (fun item ->
                  match item with
                  | Sexp.List [ Sexp.Atom "counts"; cat ] ->
                      let* cat = atom cat in
                      Ok (counts := Some cat)
                  | Sexp.List [ Sexp.Atom "rating"; r ] ->
                      let* r = float r in
                      if r < 1. || r > 3. then fail item "ratings go from 1 to 3"
                      else Ok (rating := Some r)
                  | Sexp.List [ Sexp.Atom "not-before"; tag ] -> (
                      let* name = atom tag in
                      match Profile.of_tag profile name with
                      | Some sem -> Ok (not_before := Some (sem, item))
                      | None -> fail tag "expected a semester like BA5 or MA2")
                  | Sexp.List (Sexp.Atom f :: _)
                    when not (List.mem f [ "want-at"; "maybe-at"; "took" ]) ->
                      fail item
                        "unknown field %s (expected counts, rating, not-before, or a \
                         choice)"
                        f
                  | _ ->
                      let* v = choice item in
                      Ok (ch := Some v))
                items
              |> Result.map ignore
            in
            Ok
              [
                Entry
                  {
                    c;
                    at = s;
                    counts = !counts;
                    ch = !ch;
                    rating = !rating;
                    not_before = !not_before;
                  };
              ]
        | [] -> fail s "expected (course CODE ...)")
    | "note" -> (
        match args with
        | [ c; text ] ->
            let* c = code c in
            let* text = atom text in
            Ok [ Note (c, text) ]
        | _ -> fail s "expected (note COURSE \"text\")")
    | "requires" -> edge Prereq.Required args s
    | "recommends" -> edge Prereq.Recommended args s
    | "assume-taken" -> map (fun cs -> [ Assume cs ]) (fun _ -> all code args) s
    | "question" -> (
        match args with
        | [ k; v ] ->
            let* k = atom k in
            let* v = atom v in
            Ok [ Question (k, v) ]
        | _ -> fail s "expected (question \"topic\" \"text\")")
    | h ->
        fail s
          "unknown section %s (expected course, local, note, requires, recommends, \
           assume-taken or question)"
          h
  in
  List.concat (forms doc decode)

(* ── edits.sexp ── *)
let edits_doc ~known doc =
  let decode s =
    let* head, args = form s in
    let* edit =
      match (head, args) with
      | "set", [ c; ch ] ->
          let* c = code c in
          let* ch = choice ch in
          Ok (Edit.Set (c, ch))
      | "rate", [ c; Sexp.Atom "none" ] -> map (fun c -> Edit.Rate (c, None)) code c
      | "rate", [ c; r ] ->
          let* c = code c in
          let* r = float r in
          Ok (Edit.Rate (c, Some r))
      | _ -> fail s "expected (set COURSE CHOICE) or (rate COURSE N|none)"
    in
    let c =
      match edit with
      | Edit.Set (c, _) | Edit.Rate (c, _) -> c
    in
    if known c then Ok edit
    else
      fail s "%s isn't in the catalogue or your plan any more; delete this line"
        (Code.to_string c)
  in
  forms doc decode
